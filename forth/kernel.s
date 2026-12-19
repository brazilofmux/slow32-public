.text
.global main

# Register assignments
# r0: Zero
# r1-r2: Temp
# r3-r10: C Args (volatile)
# r11-r25: Saved/General
# r26: IP (Instruction Pointer)
# r27: RSP (Return Stack Pointer)
# r28: DSP (Data Stack Pointer)
# r29: System Stack (SP)
# r30: Frame Pointer
# r31: Link Register

# Indirect threaded code: IP points to a list of XTs, each XT a cell
# holding its code address, so NEXT is two dependent loads (W = *IP,
# then *W) and a jump.

# Entry point
main:
    # A terminal on the input: the banner and the prompts are for it
    add r3, r0, r0
    jal isatty
    lui r2, %hi(var_tty)
    addi r2, r2, %lo(var_tty)
    stw r2, r1, 0

    # Initialize stacks
    lui r28, %hi(dstack_top)
    addi r28, r28, %lo(dstack_top)
    
    lui r27, %hi(rstack_top)
    addi r27, r27, %lo(rstack_top)

    # Set IP to the start of our Forth program (COLD_START)
    lui r26, %hi(cold_start_body)
    addi r26, r26, %lo(cold_start_body)

    # Start the interpreter
    jal r0, next

# The Inner Interpreter
next:
    ldw r25, r26, 0    # W = *IP (XT pointer)
    addi r26, r26, 4   # IP++
    ldw r24, r25, 0    # code pointer = *XT
    jalr r0, r24, 0    # Jump to code pointer

# ----------------------------------------------------------------------
# Primitives with Dictionary Headers
# ----------------------------------------------------------------------
# Link format: Points to previous word's header (start)
# Header: Link(4), Len(1), Name(N), Padding(Align 2), XT(4)

# Word: EXIT
.text
    .align 2
head_exit:
    .word 0            # Link (First word)
    .byte 0x24  # compile-only
    .ascii "EXIT"
    .align 2
xt_exit:
    .word exit_word

exit_word:
    ldw r26, r27, 0    # IP = *RSP
    addi r27, r27, 4   # RSP++
    jal r0, next

# Word: DOCOL (Internal)
docol_word:
    addi r27, r27, -4  # RSP--
    stw r27, r26, 0    # *RSP = IP (Save old IP)
    addi r26, r25, 4   # IP = XT + 4 (body)
    jal r0, next

# Word: DOCREATE (Internal) - runtime for CREATE'd words
# Layout: [docreate] [does-cell] [data...]
#          W          W+4         W+8 = PFA
docreate:
    addi r1, r25, 8    # PFA = W + 8 (skip code-ptr + does-cell)
    addi r28, r28, -4
    stw r28, r1, 0     # push PFA
    jal r0, next

# Word: DODOES (Internal) - runtime for DOES> modified words
# Layout: [dodoes] [does-thread-addr] [data...]
#          W        W+4                W+8 = PFA
dodoes:
    addi r1, r25, 8    # PFA = W + 8
    addi r28, r28, -4
    stw r28, r1, 0     # push PFA
    addi r27, r27, -4
    stw r27, r26, 0    # push IP to return stack
    ldw r26, r25, 4    # IP = does-thread (from XT+4)
    jal r0, next

# Word: LIT ( -- x ) runtime: push next cell from instruction stream
.text
    .align 2
head_lit:
    .word head_exit
    .byte 3
    .ascii "LIT"
    .align 2
xt_lit:
    .word lit_word
lit_word:
    ldw r1, r26, 0     # r1 = *IP
    addi r26, r26, 4   # IP++
    addi r28, r28, -4  # DSP--
    stw r28, r1, 0     # *DSP = r1
    jal r0, next

# Word: EXECUTE ( xt -- )
.text
    .align 2
head_execute:
    .word head_lit
    .byte 7
    .ascii "EXECUTE"
    .align 2
xt_execute:
    .word execute_word

execute_word:
    ldw r25, r28, 0     # xt = *DSP
    addi r28, r28, 4    # DSP++
    ldw r24, r25, 0     # code pointer
    jalr r0, r24, 0

# Word: DUP ( a -- a a )
.text
    .align 2
head_dup:
    .word head_execute
    .byte 3
    .ascii "DUP"
    .align 2
xt_dup:
    .word dup_word

dup_word:
    ldw r1, r28, 0     # r1 = TOS
    addi r28, r28, -4  # DSP--
    stw r28, r1, 0     # Push r1
    jal r0, next

# Word: DROP ( a -- )
.text
    .align 2
head_drop:
    .word head_dup
    .byte 4
    .ascii "DROP"
    .align 2
xt_drop:
    .word drop_word

drop_word:
    addi r28, r28, 4   # DSP++
    jal r0, next

# Word: SWAP ( a b -- b a )
.text
    .align 2
head_swap:
    .word head_drop
    .byte 4
    .ascii "SWAP"
    .align 2
xt_swap:
    .word swap_word

swap_word:
    ldw r1, r28, 0     # r1 = b (TOS)
    ldw r2, r28, 4     # r2 = a (TOS+4)
    stw r28, r2, 0     # *DSP = a (New TOS)
    stw r28, r1, 4     # *(DSP+4) = b
    jal r0, next

# Word: EMIT ( c -- )
.text
    .align 2
head_emit:
    .word head_swap
    .byte 4
    .ascii "EMIT"
    .align 2
xt_emit:
    .word emit_word

emit_word:
    ldw r3, r28, 0     # r3 = TOS
    addi r28, r28, 4   # DSP++
    debug r3
    jal r0, next

# Word: KEY ( -- c )
.text
    .align 2
head_key:
    .word head_emit
    .byte 3
    .ascii "KEY"
    .align 2
xt_key:
    .word key_word

key_word:
    jal getchar
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: FIND ( c-addr -- xt | 0 )
.text
    .align 2
head_find:
    .word head_key
    .byte 4
    .ascii "FIND"
    .align 2
xt_find:
    .word find_word

# FIND ( c-addr -- xt flag | 0 0 )
# flag = 1 if the word is IMMEDIATE, 0 otherwise
# Searches all wordlists in the search order
find_word:
    ldw r4, r28, 0     # r4 = counted search string
    addi r28, r28, 4   # pop input
    ldbu r2, r4, 0     # r2 = len
    addi r3, r4, 1     # r3 = chars

    # The definition's locals come first, whatever the search order
    # (13.3.3.1): a short list, searched without the cache
    lui r12, %hi(var_locals)
    addi r12, r12, %lo(var_locals)
    ldw r12, r12, 0
find_locals_next:
    beq r12, r0, find_search_order
    ldbu r13, r12, 4
    addi r14, r0, 0x1F
    and r13, r13, r14
    bne r13, r2, find_locals_skip
    jal r19, dict_cmp
    bne r16, r0, find_locals_skip
    add r5, r12, r0
    jal r0, find_match
find_locals_skip:
    ldw r12, r12, 0
    jal r0, find_locals_next

find_search_order:
    # Set up search order iteration
    lui r20, %hi(search_order)
    addi r20, r20, %lo(search_order)   # r20 = search_order base
    add r21, r0, r0                    # r21 = index (0)
    lui r22, %hi(search_order_count)
    addi r22, r22, %lo(search_order_count)
    ldw r22, r22, 0                    # r22 = count

find_search_next_wl:
    bge r21, r22, find_fail            # all wordlists exhausted
    add r23, r21, r21
    add r23, r23, r23                  # r23 = index * 4
    add r23, r20, r23                  # r23 = &search_order[index]
    ldw r5, r23, 0                     # r5 = wid (pointer to head cell)
    jal r31, dict_find                 # r5 = header, or 0
    bne r5, r0, find_match
    addi r21, r21, 1                   # next wordlist
    jal r0, find_search_next_wl

find_match:
    # Found. The interpreter checks this header's compile-only bit.
    lui r6, %hi(var_found_header)
    addi r6, r6, %lo(var_found_header)
    stw r6, r5, 0
    ldbu r6, r5, 4     # len/flags
    addi r7, r0, 0x1F
    and r8, r6, r7     # name length
    # XT is at header + aligned(5 + len)
    addi r5, r5, 5
    add r5, r5, r8     # r5 = end of name string
    addi r10, r0, -4
    addi r5, r5, 3
    and r5, r5, r10

    # Push xt pointer and immediate flag
    addi r28, r28, -4
    stw r28, r5, 0     # xt

    addi r10, r0, 0x80
    and r6, r6, r10
    beq r6, r0, find_not_immediate
    addi r6, r0, 1     # IMMEDIATE
    jal r0, find_push_flag
find_not_immediate:
    addi r6, r0, -1    # normal (Forth 2012: -1, not 1)
find_push_flag:
    addi r28, r28, -4
    stw r28, r6, 0     # flag

    jal r0, next

find_fail:
    addi r28, r28, -4
    stw r28, r4, 0     # c-addr back (Forth 2012: c-addr 0, not 0 0)
    addi r28, r28, -4
    stw r28, r0, 0     # flag = 0
    jal r0, next

# ----------------------------------------------------------------------
# Dictionary lookup with a cache (forth/ISSUES.md item 8).  The dictionary
# is still the linked list the headers form; dict_cache is a direct-mapped
# table of 1024 entries {hash, wid, header, epoch} in front of it.  A hit is
# verified (same wid, not smudged, same length, same name folded) so a stale
# or colliding entry can only cost the linear search it would have done
# anyway.  A miss is remembered as header 0 with the epoch, and every new
# header bumps the epoch (dict_cache_add), so a name that was undefined is
# searched again only after something was defined.  MARKER clears the table
# (DICT-CACHE-CLEAR): it moves DP back, and a header behind a stale entry
# may then be overwritten by anything.
#
# dict_hash: r8 = addr, r9 = len -> r6 = hash (FNV-1a, letters folded, seeded
#            with the length).  Clobbers r7, r10, r11.  Link r19.
# dict_cmp:  r12 = header, r3 = name, r2 = len -> r16 = 0 when equal.
#            Clobbers r8, r9, r15-r18 (not r10-r11: dict_find keeps its entry in r11).  Link r19.
# dict_find: r3 = name, r2 = len, r5 = wid -> r5 = header or 0.
#            Clobbers r6-r19; keeps r2, r3, r4, r20+.  Link r31.
# dict_cache_add: r12 = header, r5 = wid: enter it, bump the epoch.
#            Clobbers r6-r11, r15-r19.  Link r31.
# ----------------------------------------------------------------------
dict_hash:
    add r6, r9, r0
    lui r7, 0x1000
    addi r7, r7, 0x193       # 16777619
dh_loop:
    beq r9, r0, dh_done
    ldbu r10, r8, 0
    addi r11, r0, 97
    blt r10, r11, dh_fold
    addi r11, r0, 122
    bgt r10, r11, dh_fold
    addi r10, r10, -32
dh_fold:
    xor r6, r6, r10
    mul r6, r6, r7
    addi r8, r8, 1
    addi r9, r9, -1
    jal r0, dh_loop
dh_done:
    jalr r0, r19, 0

dict_cmp:
    addi r15, r12, 5
    add r8, r3, r0
    add r9, r2, r0
dc_loop:
    beq r9, r0, dc_equal
    ldbu r17, r15, 0
    ldbu r18, r8, 0
    addi r16, r0, 97
    blt r18, r16, dc_fold
    addi r16, r0, 122
    bgt r18, r16, dc_fold
    addi r18, r18, -32
dc_fold:
    bne r17, r18, dc_diff
    addi r15, r15, 1
    addi r8, r8, 1
    addi r9, r9, -1
    jal r0, dc_loop
dc_equal:
    add r16, r0, r0
    jalr r0, r19, 0
dc_diff:
    addi r16, r0, 1
    jalr r0, r19, 0

dict_find:
    addi r14, r0, 31
    bgeu r14, r2, df_len_ok
    add r2, r14, r0          # a header keeps 31 characters: look up the same 31
df_len_ok:
    add r8, r3, r0
    add r9, r2, r0
    jal r19, dict_hash       # r6 = hash
    addi r10, r0, 1023
    and r10, r6, r10
    add r10, r10, r10
    add r10, r10, r10
    add r10, r10, r10
    add r10, r10, r10        # * 16
    lui r11, %hi(dict_cache)
    addi r11, r11, %lo(dict_cache)
    add r11, r11, r10        # r11 = entry
    ldw r12, r11, 0
    bne r12, r6, df_miss
    ldw r12, r11, 4
    bne r12, r5, df_miss
    ldw r12, r11, 8
    beq r12, r0, df_negative
    ldbu r13, r12, 4
    addi r14, r0, 0x40
    and r14, r13, r14
    bne r14, r0, df_miss     # smudged: being defined
    addi r14, r0, 0x1F
    and r13, r13, r14
    bne r13, r2, df_miss
    jal r19, dict_cmp
    bne r16, r0, df_miss
    add r5, r12, r0
    jalr r0, r31, 0
df_negative:
    ldw r12, r11, 12
    lui r13, %hi(cache_epoch)
    addi r13, r13, %lo(cache_epoch)
    ldw r13, r13, 0
    bne r12, r13, df_miss    # something was defined since: look again
    add r5, r0, r0
    jalr r0, r31, 0
df_miss:
    ldw r12, r5, 0           # head of the wordlist
df_loop:
    beq r12, r0, df_store
    ldbu r13, r12, 4
    addi r14, r0, 0x40
    and r14, r13, r14
    bne r14, r0, df_next     # smudged
    addi r14, r0, 0x1F
    and r13, r13, r14
    bne r13, r2, df_next
    jal r19, dict_cmp
    beq r16, r0, df_store
df_next:
    ldw r12, r12, 0
    jal r0, df_loop
df_store:
    stw r11, r6, 0
    stw r11, r5, 4
    stw r11, r12, 8
    lui r13, %hi(cache_epoch)
    addi r13, r13, %lo(cache_epoch)
    ldw r13, r13, 0
    stw r11, r13, 12
    add r5, r12, r0
    jalr r0, r31, 0

dict_cache_add:
    ldbu r9, r12, 4
    addi r10, r0, 0x1F
    and r9, r9, r10
    addi r8, r12, 5
    jal r19, dict_hash
    addi r10, r0, 1023
    and r10, r6, r10
    add r10, r10, r10
    add r10, r10, r10
    add r10, r10, r10
    add r10, r10, r10
    lui r11, %hi(dict_cache)
    addi r11, r11, %lo(dict_cache)
    add r11, r11, r10
    stw r11, r6, 0
    stw r11, r5, 4
    stw r11, r12, 8
    lui r15, %hi(cache_epoch)
    addi r15, r15, %lo(cache_epoch)
    ldw r16, r15, 0
    addi r16, r16, 1
    stw r15, r16, 0
    stw r11, r16, 12
    jalr r0, r31, 0

# Word: BYE
.text
    .align 2
head_bye:
    .word head_find
    .byte 3
    .ascii "BYE"
    .align 2
xt_bye:
    .word docol_word   # BYE runs (BYE-HOOK)'s xt, if one is set, then halts
    .word xt_run_bye_hook
    .word xt_paren_halt
xt_paren_halt:
    .word bye_word
xt_run_bye_hook:
    .word run_bye_hook_word

# (BYE-HOOK)'s xt, if one is set: the prelude's writes the block buffers
# UPDATE marked, as the end of the input does through BYE
run_bye_hook_word:
    lui r1, %hi(var_bye_hook)
    addi r1, r1, %lo(var_bye_hook)
    ldw r25, r1, 0
    beq r25, r0, next
    ldw r24, r25, 0
    jalr r0, r24, 0

bye_word:
    lui r1, %hi(var_exit_status)   # 0, or 1 after an uncaught error off a terminal
    addi r1, r1, %lo(var_exit_status)
    ldw r1, r1, 0      # r1 is the halt exit value
    halt

# Word: (EXIT-STATUS) ( -- a-addr ) the status BYE, and the end of the
# input, exit with: (QUIT-HOOK) makes it 1 when an error reaches QUIT
# and the input is not a terminal
.text
    .align 2
head_exit_status:
    .word head_bye
    .byte 13
    .ascii "(EXIT-STATUS)"
    .align 2
    .word exit_status_word
exit_status_word:
    lui r1, %hi(var_exit_status)
    addi r1, r1, %lo(var_exit_status)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: (BYE-HOOK) ( -- a-addr ) variable: an xt BYE runs before it halts
.text
    .align 2
head_bye_hook:
    .word head_exit_status
    .byte 10
    .ascii "(BYE-HOOK)"
    .align 2
    .word bye_hook_word
bye_hook_word:
    lui r1, %hi(var_bye_hook)
    addi r1, r1, %lo(var_bye_hook)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: (TERMINAL?) ( -- flag ) the input is a terminal
.text
    .align 2
head_terminal_q:
    .word head_bye_hook
    .byte 11
    .ascii "(TERMINAL?)"
    .align 2
    .word terminal_q_word
terminal_q_word:
    lui r1, %hi(var_tty)
    addi r1, r1, %lo(var_tty)
    ldw r1, r1, 0
    sltu r1, r0, r1    # isatty's nonzero -> 1
    sub r1, r0, r1     # 1 -> -1
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: (ACCEPT) ( c-addr +n -- +n' | -1 ) the text interpreter's line
# reader: at most +n chars into c-addr, to a newline; -1 at the end of
# the input.  It also makes them the input (#TIB, >IN 0), which is what
# REFILL wants and what the standard's ACCEPT, in the prelude, must not do.
.text
    .align 2
head_accept:
    .word head_terminal_q
    .byte 8
    .ascii "(ACCEPT)"
    .align 2
xt_accept:
    .word accept_word

accept_word:
    ldw r4, r28, 0     # r4 = max length (+n)
    ldw r5, r28, 4     # r5 = buffer address (c-addr)
    addi r28, r28, 8   # Pop both args; DSP now points above inputs
    
    add r6, r0, r0     # r6 = count (i)
    
accept_loop:
    beq r6, r4, accept_done   # If count == max, done
    
    # We need to save regs before calling C? 
    # r4, r5, r6 are caller-saved in C ABI?
    # Yes, r3-r10 are volatile.
    # We must save our loop state (r4, r5, r6).
    # Easier: Use saved registers r11-r25 for the loop state.
    # r11 = max len
    # r12 = buffer addr
    # r13 = count
    
    add r11, r4, r0
    add r12, r5, r0
    add r13, r6, r0
    
    jal getchar        # r1 = char
    
    # Restore/Move back to loop regs
    add r4, r11, r0
    add r5, r12, r0
    add r6, r13, r0
    
    # Check EOF (-1)
    addi r2, r0, -1
    beq r1, r2, accept_eof

    # Check Newline (10)
    addi r2, r0, 10
    beq r1, r2, accept_done

    # Check CR (13) - treat as newline
    addi r2, r0, 13
    beq r1, r2, accept_done
    
    # Store char
    add r7, r5, r6     # addr + i
    stb r7, r1, 0
    
    addi r6, r6, 1     # i++
    jal r0, accept_loop

accept_eof:
    # EOF with no chars read: return -1 to signal EOF
    bne r6, r0, accept_done  # if we already read something, return count
    addi r6, r0, -1           # signal EOF
accept_done:
    addi r28, r28, -4  # push result
    stw r28, r6, 0     # Store count

    # Update #TIB and reset >IN (use count or 0 for EOF)
    add r7, r6, r0      # save count
    blt r6, r0, accept_eof_tib  # if EOF (-1), set #TIB=0
    lui r8, %hi(var_source_len)
    addi r8, r8, %lo(var_source_len)
    stw r8, r6, 0
    jal r0, accept_reset_in
accept_eof_tib:
    lui r8, %hi(var_source_len)
    addi r8, r8, %lo(var_source_len)
    stw r8, r0, 0
accept_reset_in:
    lui r8, %hi(var_to_in)
    addi r8, r8, %lo(var_to_in)
    stw r8, r0, 0
    jal r0, next


# Word: PARSE-WORD ( -- c-addr u )
# Skips leading delimiters (space=32)
# Parses until next delimiter
# Returns string address (in SOURCE) and length
# Updates >IN
.text
    .align 2
head_parse_name:
    .word head_accept
    .byte 10
    .ascii "PARSE-NAME"
    .align 2
xt_parse_name:
    .word parse_word_word

head_parse_word:
    .word head_parse_name
    .byte 10
    .ascii "PARSE-WORD"
    .align 2
xt_parse_word:
    .word parse_word_word

parse_word_word:
    # Load SOURCE base, #TIB, >IN
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0           # r1 = SOURCE base
    
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0           # r2 = #TIB (Limit)
    
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0           # r4 = >IN (Current Offset)
    
    # 1. Skip leading spaces
parse_skip:
    bge r4, r2, parse_fail  # If >IN >= #TIB, fail (return 0 0)
    
    add r5, r1, r4          # current addr = TIB + >IN
    ldbu r6, r5, 0          # load char
    
    addi r7, r0, 32         # Space, and every control character below it (3.4.1.1)
    bltu r7, r6, parse_found # If not whitespace (c > 32), found start
    
    addi r4, r4, 1          # >IN++
    jal r0, parse_skip

parse_found:
    add r11, r1, r4         # r11 = Start Address
    add r12, r4, r0         # r12 = Start Index
    
    # 2. Scan until space or end
parse_scan:
    bge r4, r2, parse_end   # If >IN >= #TIB, end
    
    add r5, r1, r4
    ldbu r6, r5, 0
    
    addi r7, r0, 32         # Space, and every control character below it
    bgeu r7, r6, parse_end  # If whitespace (c <= 32), end
    
    addi r4, r4, 1          # >IN++
    jal r0, parse_scan

parse_end:
    # r4 is now at the delimiter (or end)
    # Length = r4 - r12
    sub r13, r4, r12
    
    # Update >IN variable
    stw r3, r4, 0
    
    # Push ( addr len )
    addi r28, r28, -4
    stw r28, r11, 0    # Push addr
    addi r28, r28, -4
    stw r28, r13, 0    # Push len
    jal r0, next

parse_fail:
    # Return ( 0 0 )
    addi r28, r28, -4
    stw r28, r0, 0
    addi r28, r28, -4
    stw r28, r0, 0
    jal r0, next


# Word: TYPE ( c-addr u -- )
.text
    .align 2
head_type:
    .word head_parse_word
    .byte 4
    .ascii "TYPE"
    .align 2
xt_type:
    .word type_word

type_word:
    ldw r4, r28, 0     # r4 = len
    ldw r5, r28, 4     # r5 = addr
    addi r28, r28, 8   # Pop both
    
    add r6, r0, r0     # i = 0
type_loop:
    bge r6, r4, type_done

    add r7, r5, r6     # addr + i
    ldbu r3, r7, 0     # char
    debug r3

    addi r6, r6, 1
    jal r0, type_loop

type_done:
    jal r0, next

# Word: DOT ( n -- ) print number in current BASE with trailing space
.text
    .align 2
head_dot:
    .word head_type
    .byte 1
    .ascii "."
    .align 2
xt_dot:
    .word dot_word
dot_word:
    jal dot_print_sub
    jal r0, next

dot_print_sub:
    add r16, r31, r0     # save caller return
    ldw r4, r28, 0     # n
    addi r28, r28, 4   # pop

    # Load BASE
    lui r5, %hi(var_base)
    addi r5, r5, %lo(var_base)
    ldw r5, r5, 0      # base

    add r6, r0, r0     # sign flag
    add r10, r4, r0    # work = n

    # n<0: remember the sign and negate, in every BASE (6.1.0180; HEX -1 .
    # used to print "/", a digit computed from a signed remainder)
    blt r4, r0, dot_make_positive
    jal r0, dot_no_sign
dot_make_positive:
    sub r10, r0, r10   # work = -n
    addi r6, r0, 1     # sign = 1
dot_no_sign:

    # Set buffer end (use pno_buf, grows downward)
    lui r8, %hi(pno_buf)
    addi r8, r8, %lo(pno_buf)
    addi r8, r8, 127   # buffer end
    add r9, r8, r0     # keep end pointer

    # Special case n==0
    bne r10, r0, dot_loop
    addi r8, r8, -1
    addi r7, r0, 48    # '0'
    stb r8, r7, 0
    jal r0, dot_digits_done

dot_loop:
    bge r10, r0, dot_div
    # work = 2^31 (MIN-INT negated); there is no unsigned divide, so divide
    # its half and double: quot = 2*(h/b) + (2*(h%b))/b, rem = (2*(h%b))%b
    addi r7, r0, 1
    srl r11, r10, r7   # h = work >>> 1
    div r17, r11, r5
    rem r12, r11, r5
    add r17, r17, r17
    add r12, r12, r12  # 2*(h%b) < 72
    div r18, r12, r5
    rem r12, r12, r5
    add r11, r17, r18
    jal r0, dot_divided
dot_div:
    div r11, r10, r5   # quot = work / base
    rem r12, r10, r5   # rem  = work % base
dot_divided:
    add r10, r11, r0   # work = quot

    # Convert digit to ASCII
    addi r7, r0, 10
    blt r12, r7, dot_digit_numeric
    addi r12, r12, 55  # 'A' = 65 -> 10 -> +55
    jal r0, dot_store_digit
dot_digit_numeric:
    addi r12, r12, 48
dot_store_digit:
    addi r8, r8, -1
    stb r8, r12, 0

    bne r10, r0, dot_loop

dot_digits_done:
    # Add sign if needed
    beq r6, r0, dot_build_done
    addi r8, r8, -1
    addi r7, r0, 45    # '-'
    stb r8, r7, 0

dot_build_done:
    sub r13, r9, r8    # len = end - start

    # Append trailing space
    addi r7, r0, 32
    stb r9, r7, 0
    addi r13, r13, 1   # include space

    # Emit string manually (non-recursive)
    add r14, r8, r0     # ptr
    add r15, r13, r0    # remaining
dot_emit_loop:
    beq r15, r0, dot_emit_done
    ldbu r3, r14, 0
    debug r3
    addi r14, r14, 1
    addi r15, r15, -1
    jal r0, dot_emit_loop
dot_emit_done:
    add r31, r16, r0
    jalr r0, r31, 0


# Word: HELLO ( -- )
.text
    .align 2
head_hello:
    .word head_dot    # Linked to DOT
    .byte 5
    .ascii "HELLO"
    .align 2
xt_hello:
    .word docol_word
    .word xt_lit
    .word 72
    .word xt_emit  # H
    .word xt_lit
    .word 101
    .word xt_emit # e
    .word xt_lit
    .word 108
    .word xt_emit # l
    .word xt_lit
    .word 108
    .word xt_emit # l
    .word xt_lit
    .word 111
    .word xt_emit # o
    .word xt_lit
    .word 10
    .word xt_emit  # \n
    .word xt_exit


# Word: STATE ( -- a-addr )
.text
    .align 2
head_state:
    .word head_hello
    .byte 5
    .ascii "STATE"
    .align 2
xt_state:
    .word state_word
state_word:
    lui r1, %hi(var_state)
    addi r1, r1, %lo(var_state)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: BASE ( -- a-addr )
.text
    .align 2
head_base:
    .word head_state
    .byte 4
    .ascii "BASE"
    .align 2
xt_base:
    .word base_word
base_word:
    lui r1, %hi(var_base)
    addi r1, r1, %lo(var_base)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: BASE! ( x -- ) store into BASE without needing addr
.text
    .align 2
head_base_store:
    .word head_base
    .byte 5
    .ascii "BASE!"
    .align 2
xt_base_store:
    .word base_store_word
base_store_word:
    ldw r1, r28, 0     # x
    addi r28, r28, 4   # pop
    lui r2, %hi(var_base)
    addi r2, r2, %lo(var_base)
    stw r2, r1, 0      # *var_base = x
    jal r0, next

# Word: LATEST ( -- a-addr ) address of latest dictionary pointer
.text
    .align 2
head_latest:
    .word head_base_store
    .byte 6
    .ascii "LATEST"
    .align 2
xt_latest:
    .word latest_word
latest_word:
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0      # r1 = current compilation wid
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: HERE ( -- addr ) the data-space pointer (Forth 2012 6.1.1650).
# It used to push the ADDRESS of the pointer variable, so the prelude's
# HERE 128 + for PAD landed on interp_saved_ip, and BLANKing PAD took the
# interpreter down; DP below is the variable for HERE ! / HERE @ callers.
.text
    .align 2
head_here:
    .word head_latest
    .byte 4
    .ascii "HERE"
    .align 2
xt_here:
    .word here_word
here_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r1, r1, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: DP ( -- a-addr ) the variable HERE reads
.text
    .align 2
head_dp:
    .word head_here
    .byte 2
    .ascii "DP"
    .align 2
xt_dp:
    .word dp_word
dp_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: NUMBER-HOOK ( -- a-addr ) variable: xt run on a token NUMBER rejects,
# ( c-addr -- d 2 | n 1 | 0 ); the prelude installs (DNUMBER) for 1. -1. doubles
.text
    .align 2
head_number_hook:
    .word head_dp
    .byte 11
    .ascii "NUMBER-HOOK"
    .align 2
xt_number_hook:
    .word number_hook_word
number_hook_word:
    lui r1, %hi(var_number_hook)
    addi r1, r1, %lo(var_number_hook)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: DICT-CACHE-CLEAR ( -- ) forget every cached lookup; MARKER runs it
# after moving DP back, since a header behind an entry may be overwritten
.text
    .align 2
head_dict_cache_clear:
    .word head_number_hook
    .byte 16
    .ascii "DICT-CACHE-CLEAR"
    .align 2
xt_dict_cache_clear:
    .word dict_cache_clear_word
dict_cache_clear_word:
    lui r1, %hi(dict_cache)
    addi r1, r1, %lo(dict_cache)
    lui r2, 1                # 4096 = 1024 entries * 4 cells
dcc_loop:
    stw r1, r0, 0
    addi r1, r1, 4
    addi r2, r2, -1
    bne r2, r0, dcc_loop
    lui r1, %hi(cache_epoch)
    addi r1, r1, %lo(cache_epoch)
    ldw r2, r1, 0
    addi r2, r2, 1
    stw r1, r2, 0
    jal r0, next

# Word: TIB ( -- a-addr )
.text
    .align 2
head_tib:
    .word head_dict_cache_clear
    .byte 3
    .ascii "TIB"
    .align 2
xt_tib:
    .word tib_word
tib_word:
    lui r1, %hi(tib)
    addi r1, r1, %lo(tib)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: SOURCE-PTR ( -- a-addr )
.text
    .align 2
head_source_ptr:
    .word head_tib
    .byte 10
    .ascii "SOURCE-PTR"
    .align 2
xt_source_ptr:
    .word source_ptr_word
source_ptr_word:
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TOIN ( -- a-addr )
.text
    .align 2
head_to_in:
    .word head_source_ptr
    .byte 4
    .ascii "TOIN"
    .align 2
xt_to_in:
    .word to_in_word
to_in_word:
    lui r1, %hi(var_to_in)
    addi r1, r1, %lo(var_to_in)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: NTIB ( -- a-addr ) - Length of TIB
.text
    .align 2
head_num_tib:
    .word head_to_in
    .byte 4
    .ascii "NTIB"
    .align 2
xt_num_tib:
    .word num_tib_word
num_tib_word:
    lui r1, %hi(var_source_len)
    addi r1, r1, %lo(var_source_len)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: ! ( x a-addr -- )
.text
    .align 2
head_store:
    .word head_num_tib
    .byte 1
    .ascii "!"
    .align 2
xt_store:
    .word store_word

store_word:
    ldw r1, r28, 0     # addr
    ldw r2, r28, 4     # x
    addi r28, r28, 8   # Pop
    stw r1, r2, 0      # *addr = x (Remember: stw base, src, offset)
    jal r0, next

# Word: @ ( a-addr -- x )
.text
    .align 2
head_fetch:
    .word head_store
    .byte 1
    .ascii "@"
    .align 2
xt_fetch:
    .word fetch_word

fetch_word:
    ldw r1, r28, 0     # addr
    ldw r2, r1, 0      # x = *addr
    stw r28, r2, 0     # Replace TOS
    jal r0, next

# Word: CR ( -- )
.text
    .align 2
head_cr:
    .word head_fetch
    .byte 2
    .ascii "CR"
    .align 2
xt_cr:
    .word cr_word
cr_word:
    addi r3, r0, 10
    debug r3
    jal r0, next

# Word: C@ ( c-addr -- x ) unsigned byte fetch
.text
    .align 2
head_cfetch:
    .word head_cr
    .byte 2
    .ascii "C@"
    .align 2
xt_cfetch:
    .word cfetch_word
cfetch_word:
    ldw r1, r28, 0     # addr
    ldbu r2, r1, 0     # byte
    stw r28, r2, 0     # replace TOS
    jal r0, next

# Word: OVER ( a b -- a b a )
.text
    .align 2
head_over:
    .word head_cfetch
    .byte 4
    .ascii "OVER"
    .align 2
xt_over:
    .word over_word
over_word:
    ldw r1, r28, 4     # fetch second stack item
    addi r28, r28, -4  # push
    stw r28, r1, 0
    jal r0, next

# Word: >R ( x -- )  move to return stack
.text
    .align 2
head_to_r:
    .word head_over
    .byte 2
    .ascii ">R"
    .align 2
xt_to_r:
    .word to_r_word
to_r_word:
    ldw r1, r28, 0
    addi r28, r28, 4   # pop data
    addi r27, r27, -4
    stw r27, r1, 0
    jal r0, next

# Word: R> ( -- x )  move from return stack
.text
    .align 2
head_r_from:
    .word head_to_r
    .byte 2
    .ascii "R>"
    .align 2
xt_r_from:
    .word r_from_word
r_from_word:
    ldw r1, r27, 0
    addi r27, r27, 4
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: R@ ( -- x )  copy return stack top
.text
    .align 2
head_r_fetch:
    .word head_r_from
    .byte 2
    .ascii "R@"
    .align 2
xt_r_fetch:
    .word r_fetch_word
r_fetch_word:
    ldw r1, r27, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: + ( a b -- sum )
.text
    .align 2
head_plus:
    .word head_r_fetch
    .byte 1
    .ascii "+"
    .align 2
xt_plus:
    .word plus_word
plus_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    add r2, r2, r1
    addi r28, r28, 4   # pop one
    stw r28, r2, 0     # replace TOS
    jal r0, next

# Word: - ( a b -- a-b )
.text
    .align 2
head_minus:
    .word head_plus
    .byte 1
    .ascii "-"
    .align 2
xt_minus:
    .word minus_word
minus_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    sub r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: * ( a b -- a*b )
.text
    .align 2
head_mul:
    .word head_minus
    .byte 1
    .ascii "*"
    .align 2
xt_mul:
    .word mul_word
mul_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    mul r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: AND ( a b -- a&b )
.text
    .align 2
head_and:
    .word head_mul
    .byte 3
    .ascii "AND"
    .align 2
xt_and:
    .word and_word
and_word:
    ldw r1, r28, 0
    ldw r2, r28, 4
    and r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: OR ( a b -- a|b )
.text
    .align 2
head_or:
    .word head_and
    .byte 2
    .ascii "OR"
    .align 2
xt_or:
    .word or_word
or_word:
    ldw r1, r28, 0
    ldw r2, r28, 4
    or r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: = ( a b -- flag )
.text
    .align 2
head_equals:
    .word head_or
    .byte 1
    .ascii "="
    .align 2
xt_equals:
    .word equals_word
equals_word:
    ldw r1, r28, 0
    ldw r2, r28, 4
    addi r3, r0, -1   # true is all ones (Forth 2012)
    bne r1, r2, equals_zero
    jal r0, equals_push
equals_zero:
    addi r3, r0, 0
equals_push:
    addi r28, r28, 4
    stw r28, r3, 0
    jal r0, next

# Word: < ( a b -- flag ) signed
.text
    .align 2
head_less:
    .word head_equals
    .byte 1
    .ascii "<"
    .align 2
xt_less:
    .word less_word
less_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    addi r3, r0, 0
    blt r2, r1, less_set
    jal r0, less_push
less_set:
    addi r3, r0, -1   # true is all ones (Forth 2012)
less_push:
    addi r28, r28, 4
    stw r28, r3, 0
    jal r0, next

# Word: BRANCH ( -- ) (runtime for compiled loops)
.text
    .align 2
head_branch:
    .word head_less
    .byte 6
    .ascii "BRANCH"
    .align 2
xt_branch:
    .word branch_word
branch_word:
    ldw r1, r26, 0     # offset
    addi r26, r26, 4   # skip offset cell
    add r26, r26, r1   # IP += offset (offset is relative to next cell)
    jal r0, next

# Word: 0BRANCH ( flag -- ) branches if flag == 0
.text
    .align 2
head_0branch:
    .word head_branch
    .byte 7
    .ascii "0BRANCH"
    .align 2
xt_0branch:
    .word zbranch_word
zbranch_word:
    ldw r1, r28, 0     # flag
    addi r28, r28, 4   # pop flag
    bne r1, r0, zbranch_fallthrough
    ldw r1, r26, 0     # offset
    add r26, r26, r1   # IP += offset
    addi r26, r26, 4   # skip offset cell
    jal r0, next
zbranch_fallthrough:
    addi r26, r26, 4   # skip offset cell
    jal r0, next

# Word: WORD ( -- c-addr ) parses next token into word_buf as counted string
.text
    .align 2
head_word:
    .word head_0branch
    .byte 6
    .ascii "(WORD)"
    .align 2
xt_word:
    .word word_word
word_word:
    # (WORD) ( -- c-addr ): the interpreter's scanner -- BL-delimited (any
    # control character a delimiter too), the name uppercased into word_buf
    addi r22, r0, 32        # delimiter
    addi r23, r0, 1         # uppercase
    jal r0, word_scan_common

# Word: WORD ( char "<chars>ccc<char>" -- c-addr ) the standard one (6.1.2450):
# skip leading delimiters, parse to the next, a counted string in word_buf
# with its case kept, >IN past the delimiter.  When the delimiter is BL,
# every control character delimits (3.4.1.1).
.text
    .align 2
head_word_std:
    .word head_word
    .byte 4
    .ascii "WORD"
    .align 2
xt_word_std:
    .word word_std_word
word_std_word:
    ldw r22, r28, 0         # delimiter
    addi r28, r28, 4
    add r23, r0, r0         # keep case

word_scan_common:
    # the counted string's buffer: the interpreter's for (WORD), WORD's own
    # otherwise -- the words after a WORD on the same line are parsed into
    # word_buf before they run, and would read their own names from it
    lui r24, %hi(word_buf)
    addi r24, r24, %lo(word_buf)
    bne r23, r0, word_buf_chosen
    lui r24, %hi(word_buf_std)
    addi r24, r24, %lo(word_buf_std)
word_buf_chosen:
    # Load SOURCE base, #TIB, >IN
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0           # r1 = SOURCE base
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0           # r2 = #TIB
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0           # r4 = >IN

    # Skip leading delimiters
word_skip:
    bge r4, r2, word_empty
    add r5, r1, r4
    ldbu r6, r5, 0
    beq r6, r22, word_skip_next     # the delimiter itself
    addi r7, r0, 32
    bne r22, r7, word_found         # another delimiter: only it skips
    bltu r7, r6, word_found         # BL: a control character skips too
word_skip_next:
    addi r4, r4, 1
    jal r0, word_skip

word_found:
    add r12, r4, r0         # start index
    add r11, r1, r4         # start addr
    lui r5, %hi(var_token)
    addi r5, r5, %lo(var_token)
    stw r5, r11, 0          # where it starts, as written: (TOKEN)

    # Scan until the delimiter or end
word_scan:
    bge r4, r2, word_end
    add r5, r1, r4
    ldbu r6, r5, 0
    beq r6, r22, word_end
    addi r7, r0, 32
    bne r22, r7, word_scan_next
    bgeu r7, r6, word_end           # BL: a control character ends the word
word_scan_next:
    addi r4, r4, 1
    jal r0, word_scan

word_end:
    sub r13, r4, r12        # len
    bge r4, r2, word_past   # at the end of the source: nothing to step over
    addi r4, r4, 1          # >IN past the delimiter (6.1.2450); the interpreter's (WORD) too
                            # (3.4.1), so S" ." C" S\" and PARSE start at the text itself --
                            # WORD with another delimiter used to see the space after the name
word_past:
    stw r3, r4, 0           # update >IN

    # Build counted string in word_buf (uppercased); cap at 255
    addi r19, r0, 255
    bgeu r19, r13, word_len_ok
    add r13, r19, r0
word_len_ok:
    beq r23, r0, word_src_kept      # the interpreter's name: where it is in the source,
    lui r19, %hi(var_word_src)      # for a report to give it as written
    addi r19, r19, %lo(var_word_src)
    stw r19, r11, 0
word_src_kept:
    add r14, r24, r0        # the buffer chosen above
    stb r14, r13, 0         # length byte
    addi r15, r14, 1        # dest pointer
    add r16, r11, r0        # src pointer
    add r17, r0, r0         # i = 0

word_copy_loop:
    bge r17, r13, word_copy_done
    ldbu r18, r16, 0
    beq r23, r0, word_no_upper      # the standard WORD keeps the case
    addi r19, r0, 97        # 'a'
    blt r18, r19, word_no_upper
    addi r19, r0, 122       # 'z'
    bgt r18, r19, word_no_upper
    addi r18, r18, -32      # uppercase
word_no_upper:
    stb r15, r18, 0
    addi r15, r15, 1
    addi r16, r16, 1
    addi r17, r17, 1
    jal r0, word_copy_loop

word_copy_done:
    addi r28, r28, -4
    stw r28, r14, 0         # push word_buf address
    jal r0, next

word_empty:
    add r14, r24, r0
    stb r14, r0, 0          # len = 0
    addi r28, r28, -4
    stw r28, r14, 0
    jal r0, next

# Word: NUMBER ( c-addr -- n flag ) convert counted string using BASE
# Supports prefixes: $hex, #decimal, %binary, 'c' character literal
.text
    .align 2
head_number:
    .word head_word_std
    .byte 6
    .ascii "NUMBER"
    .align 2
xt_number:
    .word number_word
number_word:
    ldw r4, r28, 0      # c-addr
    addi r28, r28, 4    # pop input
    ldbu r5, r4, 0      # len
    beq r5, r0, number_fail

    lui r13, %hi(var_base)
    addi r13, r13, %lo(var_base)
    ldw r13, r13, 0     # r13 = base (may be overridden by prefix)

    addi r6, r4, 1      # ptr to chars
    add r7, r0, r0      # i = 0
    add r10, r0, r0     # accumulator
    add r11, r0, r0     # sign flag
    add r12, r0, r0     # digits seen: a prefix, sign or _ alone is no number

    # Check for leading sign
    ldbu r8, r6, 0
    addi r9, r0, 45     # '-'
    bne r8, r9, number_check_prefix
    addi r11, r0, 1     # negative
    addi r7, r7, 1
    addi r6, r6, 1

number_check_prefix:
    # Must have at least one more char after sign
    bge r7, r5, number_fail
    ldbu r8, r6, 0

    # $hex prefix
    addi r9, r0, 36     # '$'
    beq r8, r9, number_hex_prefix
    # #decimal prefix
    addi r9, r0, 35     # '#'
    beq r8, r9, number_dec_prefix
    # %binary prefix
    addi r9, r0, 37     # '%'
    beq r8, r9, number_bin_prefix
    # 'c' character literal
    addi r9, r0, 39     # single quote
    beq r8, r9, number_char_literal
    # No prefix: use current BASE
    jal r0, number_loop

number_hex_prefix:
    addi r13, r0, 16
    addi r6, r6, 1
    addi r7, r7, 1
    jal r0, number_loop

number_dec_prefix:
    addi r13, r0, 10
    addi r6, r6, 1
    addi r7, r7, 1
    jal r0, number_loop

number_bin_prefix:
    addi r13, r0, 2
    addi r6, r6, 1
    addi r7, r7, 1
    jal r0, number_loop

number_char_literal:
    # Expected form: 'c' (3 remaining chars: quote, char, quote)
    sub r8, r5, r7         # remaining = len - consumed
    addi r9, r0, 3
    bne r8, r9, number_fail
    # Check closing quote at r6+2
    ldbu r8, r6, 2
    addi r9, r0, 39        # '''
    bne r8, r9, number_fail
    # Get character value
    ldbu r10, r6, 1        # char between quotes
    lui r9, %hi(word_buf)
    addi r9, r9, %lo(word_buf)
    bne r4, r9, number_done   # the interpreter's token is uppercased: 'z' is the
    lui r9, %hi(var_token)    # character as written, after (TOKEN)'s sign and quote
    addi r9, r9, %lo(var_token)
    ldw r9, r9, 0
    add r9, r9, r7
    ldbu r10, r9, 1
    jal r0, number_done

number_loop:
    bge r7, r5, number_end
    ldbu r8, r6, 0
    addi r9, r0, 97         # 'a'
    blt r8, r9, number_no_upper
    addi r9, r0, 122        # 'z'
    bgt r8, r9, number_no_upper
    addi r8, r8, -32        # uppercase
number_no_upper:
    # Check for underscore separator (skip it)
    addi r9, r0, 95         # '_'
    bne r8, r9, number_not_sep
    addi r6, r6, 1
    addi r7, r7, 1
    jal r0, number_loop
number_not_sep:
    addi r9, r0, 58         # '9'+1
    blt r8, r9, number_digit
    addi r9, r0, 65         # 'A'
    blt r8, r9, number_fail
    addi r9, r0, 91         # 'Z'+1
    bge r8, r9, number_fail
    addi r9, r8, -55        # digit = c - 'A' + 10
    jal r0, number_have_digit

number_digit:
    addi r9, r0, 48         # '0'
    blt r8, r9, number_fail # below '0' is no digit ('-', '.', a tab: 3- used to be 27)
    addi r9, r8, -48        # digit = c - '0'

number_have_digit:
    bge r9, r13, number_fail
    mul r10, r10, r13       # acc *= base
    add r10, r10, r9        # acc += digit
    addi r12, r12, 1
    addi r6, r6, 1
    addi r7, r7, 1
    jal r0, number_loop

number_end:
    bne r12, r0, number_done
number_fail:
    addi r28, r28, -4
    stw r28, r0, 0          # n = 0
    addi r28, r28, -4
    stw r28, r0, 0          # flag = 0
    jal r0, next

number_done:
    beq r11, r0, number_push
    sub r10, r0, r10        # negate if needed
number_push:
    addi r28, r28, -4
    stw r28, r10, 0         # push n
    addi r28, r28, -4
    addi r1, r0, 1
    stw r28, r1, 0          # flag = 1
    jal r0, next

# Word: INTERPRET ( -- ) processes current TIB
.text
    .align 2
head_interpret:
    .word head_number
    .byte 9
    .ascii "INTERPRET"
    .align 2
xt_interpret:
    .word interpret_word
interpret_word:
    # A name kept for a report belongs to the error just thrown: none
    # yet in this text (a CATCH begun clears it too)
    lui r1, %hi(throw_name)
    addi r1, r1, %lo(throw_name)
    stb r1, r0, 0
interpret_loop:
    # Between words, an underflowed data stack is said (-4), as gforth
    # says it, before more is done with it.  (It runs into the deep end
    # of the return stack.  An overflow needs no check: the stack is the
    # first thing in data, and the engine stops a write below it.)
    lui r1, %hi(dstack_top)
    addi r1, r1, %lo(dstack_top)
    bltu r1, r28, interpret_underflow
    # Parse next token via WORD
    lui r7, %hi(xt_word)
    addi r7, r7, %lo(xt_word)
    lui r13, %hi(interpret_after_word)
    addi r13, r13, %lo(interpret_after_word)
    jal r0, interpret_run_xt

interpret_after_word:
    ldw r4, r28, 0           # c-addr
    ldbu r5, r4, 0           # len
    beq r5, r0, interpret_done

    # Duplicate address for number path (addr -> addr addr)
    addi r28, r28, -4
    stw r28, r4, 0

    # FIND on top address -> xt flag
    lui r7, %hi(xt_find)
    addi r7, r7, %lo(xt_find)
    lui r13, %hi(interpret_after_find)
    addi r13, r13, %lo(interpret_after_find)
    jal r0, interpret_run_xt

interpret_after_find:
    ldw r6, r28, 0           # flag: 0 not found, 1 immediate, -1 normal
    ldw r7, r28, 4           # xt (or c-addr when not found)
    bne r6, r0, interpret_found

    # Not found: drop flag+xt to expose addr
    addi r28, r28, 8         # pop flag and xt
    lui r7, %hi(xt_number)
    addi r7, r7, %lo(xt_number)
    lui r13, %hi(interpret_after_number)
    addi r13, r13, %lo(interpret_after_number)
    jal r0, interpret_run_xt

interpret_after_number:
    ldw r6, r28, 0           # flag: 0 no, 1 single, 2 double (from the hook)
    ldw r7, r28, 4           # n
    beq r6, r0, interpret_try_hook
    addi r8, r0, 2
    beq r6, r8, interpret_double

    # Number succeeded
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r9, r8, 0
    beq r9, r0, interpret_number_interp

    # Compiling: compile LIT and literal
    addi r28, r28, 8         # drop n and flag
    lui r10, %hi(var_here)
    addi r10, r10, %lo(var_here)
    ldw r11, r10, 0          # HERE
    lui r12, %hi(xt_lit)
    addi r12, r12, %lo(xt_lit)
    stw r11, r12, 0
    addi r11, r11, 4
    stw r11, r7, 0
    addi r11, r11, 4
    stw r10, r11, 0          # update HERE
    jal r0, interpret_loop

interpret_number_interp:
    addi r28, r28, 4         # drop flag, keep n
    jal r0, interpret_loop

interpret_found:
    # Stack: flag (TOS), xt
    addi r28, r28, 12        # drop flag, xt, and original c-addr
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r9, r8, 0
    beq r9, r0, interpret_execute

    # Compiling
    addi r10, r0, 1
    beq r6, r10, interpret_found_immediate

    # Compile xt
    lui r10, %hi(var_here)
    addi r10, r10, %lo(var_here)
    ldw r11, r10, 0
    stw r11, r7, 0
    addi r11, r11, 4
    stw r10, r11, 0
    jal r0, interpret_loop

interpret_found_immediate:
    add r13, r0, r0          # resume = interpret_loop
    jal r0, interpret_run_xt

interpret_execute:
    lui r1, %hi(var_found_header)
    addi r1, r1, %lo(var_found_header)
    ldw r1, r1, 0
    ldbu r2, r1, 4
    addi r3, r0, 0x20
    and r2, r2, r3
    bne r2, r0, interpret_compile_only
    add r13, r0, r0          # resume = interpret_loop
    jal r0, interpret_run_xt

interpret_underflow:
    addi r1, r0, -4           # stack underflow
    jal r0, throw_r1

interpret_compile_only:
    # Interpreting a compile-only word (3.4.3.2): keep its name for the
    # report, -14 THROW
    jal r31, save_throw_name
interpret_co_throw:
    addi r28, r28, -4
    addi r1, r0, -14
    stw r28, r1, 0
    jal r0, throw_word

interpret_run_xt:
    # r7 = XT to run
    # r13 = resume target (0 => interpret_loop)
    beq r13, r0, interpret_default_resume
    jal r0, interpret_resume_set
interpret_default_resume:
    lui r13, %hi(interpret_loop)
    addi r13, r13, %lo(interpret_loop)
interpret_resume_set:
    lui r12, %hi(interp_resume_target)
    addi r12, r12, %lo(interp_resume_target)
    stw r12, r13, 0          # save resume target

    # Save caller IP so we can resume after executing XT
    lui r10, %hi(interp_saved_ip)
    addi r10, r10, %lo(interp_saved_ip)
    stw r10, r26, 0

    # Build tiny thread: XT, interpret_resume
    lui r11, %hi(interp_exec_thread)
    addi r11, r11, %lo(interp_exec_thread)
    stw r11, r7, 0           # thread[0] = XT

    add r26, r11, r0         # IP = &thread[0]
    jal r0, next             # run XT, then interpret_resume

interpret_resume:
    lui r1, %hi(interp_saved_ip)
    addi r1, r1, %lo(interp_saved_ip)
    ldw r26, r1, 0           # restore caller IP

    lui r2, %hi(interp_resume_target)
    addi r2, r2, %lo(interp_resume_target)
    ldw r2, r2, 0
    jalr r0, r2, 0           # jump to resume target

interpret_try_hook:
    # NUMBER said no: offer the token to NUMBER-HOOK, ( c-addr -- d 2 | n 1 | 0 )
    lui r8, %hi(var_number_hook)
    addi r8, r8, %lo(var_number_hook)
    ldw r7, r8, 0
    beq r7, r0, interpret_error
    addi r28, r28, 4         # drop the flag; the dead n slot takes c-addr
    lui r9, %hi(word_buf)
    addi r9, r9, %lo(word_buf)
    stw r28, r9, 0
    lui r13, %hi(interpret_after_hook)
    addi r13, r13, %lo(interpret_after_hook)
    jal r0, interpret_run_xt
interpret_after_hook:
    ldw r6, r28, 0           # 0, 1 or 2, or -1: the hook did it all (a float)
    addi r7, r0, -1
    bne r6, r7, interpret_hook_result
    addi r28, r28, 4
    jal r0, interpret_loop
interpret_hook_result:
    bne r6, r0, interpret_after_number   # 1 or 2: as if NUMBER had said so
    addi r28, r28, -4        # a second cell, for interpret_error's drop of n and flag
    jal r0, interpret_error
interpret_double:
    # ( lo hi 2 ): compile LIT lo LIT hi, or leave lo hi
    addi r28, r28, 4         # drop the flag
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r9, r8, 0
    beq r9, r0, interpret_loop
    ldw r7, r28, 4           # lo
    ldw r6, r28, 0           # hi
    addi r28, r28, 8
    lui r10, %hi(var_here)
    addi r10, r10, %lo(var_here)
    ldw r11, r10, 0
    lui r12, %hi(xt_lit)
    addi r12, r12, %lo(xt_lit)
    stw r11, r12, 0
    stw r11, r7, 4
    stw r11, r12, 8
    stw r11, r6, 12
    addi r11, r11, 16
    stw r10, r11, 0
    jal r0, interpret_loop

interpret_error:
    addi r28, r28, 8         # drop n and flag
    lui r1, %hi(var_catch_frame)
    addi r1, r1, %lo(var_catch_frame)
    ldw r1, r1, 0
    # The name is kept for the report: (QUIT-HOOK) writes it if no CATCH
    # takes the error, and after a CATCH that throws it again
    jal r31, save_throw_name
interpret_error_throw:
    addi r28, r28, -4
    addi r1, r0, -13         # undefined word: THROW, so CATCH sees -13 (ABORT when uncaught)
    stw r28, r1, 0
    jal r0, throw_word

interpret_done:
    addi r28, r28, 4         # drop c-addr when len==0
    jal r0, next

# Word: COMMA ( x -- )  store cell at HERE and advance
.text
    .align 2
head_comma:
    .word head_interpret
    .byte 1
    .ascii ","
    .align 2
xt_comma:
    .word comma_word
comma_word:
    ldw r1, r28, 0     # x
    addi r28, r28, 4   # pop
    lui r2, %hi(var_here)
    addi r2, r2, %lo(var_here)
    ldw r3, r2, 0      # HERE
    addi r4, r3, 4
    lui r5, %hi(user_dictionary_end)
    addi r5, r5, %lo(user_dictionary_end)
    bltu r5, r4, comma_overflow
    stw r3, r1, 0
    stw r2, r4, 0      # HERE += 4
    jal r0, next
comma_overflow:
    addi r1, r0, -8           # dictionary overflow
    jal r0, throw_r1

# Word: ALLOT ( n -- )  adjust HERE by n bytes
.text
    .align 2
head_allot:
    .word head_comma
    .byte 5
    .ascii "ALLOT"
    .align 2
xt_allot:
    .word allot_word
allot_word:
    ldw r1, r28, 0     # n
    addi r28, r28, 4
    lui r2, %hi(var_here)
    addi r2, r2, %lo(var_here)
    ldw r3, r2, 0
    add r3, r3, r1     # HERE += n
    lui r4, %hi(user_dictionary_end)
    addi r4, r4, %lo(user_dictionary_end)
    bltu r4, r3, allot_overflow
    stw r2, r3, 0
    jal r0, next
allot_overflow:
    addi r1, r0, -8           # dictionary overflow
    jal r0, throw_r1

# Word: [ ( -- )  enter interpret state (IMMEDIATE)
.text
    .align 2
head_lbrac:
    .word head_allot
    .byte 0x81
    .ascii "["
    .align 2
xt_lbrac:
    .word lbrac_word
lbrac_word:
    lui r1, %hi(var_state)
    addi r1, r1, %lo(var_state)
    stw r1, r0, 0      # STATE := 0
    jal r0, next

# Word: ] ( -- )  enter compile state
.text
    .align 2
head_rbrac:
    .word head_lbrac
    .byte 1
    .ascii "]"
    .align 2
xt_rbrac:
    .word rbrac_word
rbrac_word:
    lui r1, %hi(var_state)
    addi r1, r1, %lo(var_state)
    addi r2, r0, 1
    stw r1, r2, 0      # STATE := 1
    jal r0, next

# Word: IMMEDIATE ( -- )  set IMMEDIATE bit on latest
.text
    .align 2
# Word: COMPILE-ONLY ( -- ) mark the latest definition: the text interpreter
# refuses to run it in interpretation state (-14 THROW), as the standard's
# does for IF ... +LOOP ; DOES> POSTPONE ['] [CHAR] EXIT I J UNLOOP LEAVE.
# Bit 5 of the length byte; so a name keeps at most 31 characters.
.text
    .align 2
head_compile_only:
    .word head_immediate
    .byte 12
    .ascii "COMPILE-ONLY"
    .align 2
xt_compile_only:
    .word compile_only_word
compile_only_word:
    # after :NONAME the most recent definition has no name; the newest
    # header is an older word's, and is left as it is (an ambiguous
    # condition, 6.1.1710)
    lui r1, %hi(var_noname_last)
    addi r1, r1, %lo(var_noname_last)
    ldw r1, r1, 0
    bne r1, r0, compile_only_done
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0
    ldw r2, r1, 0
    beq r2, r0, compile_only_done
    addi r2, r2, 4
    ldbu r3, r2, 0
    addi r4, r0, 0x20
    or r3, r3, r4
    stb r2, r3, 0
compile_only_done:
    jal r0, next

head_immediate:
    .word head_rbrac
    .byte 0x09         # not itself immediate: compiled, it marks the word its definition makes
    .ascii "IMMEDIATE"
    .align 2
xt_immediate:
    .word immediate_word
immediate_word:
    # after :NONAME the most recent definition has no name; the newest
    # header is an older word's, and is left as it is (an ambiguous
    # condition, 6.1.1710)
    lui r1, %hi(var_noname_last)
    addi r1, r1, %lo(var_noname_last)
    ldw r1, r1, 0
    bne r1, r0, immediate_done
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0      # r1 = wid (pointer to head cell)
    ldw r2, r1, 0      # latest header in compilation wordlist
    beq r2, r0, immediate_done
    addi r2, r2, 4     # len byte
    ldbu r3, r2, 0
    addi r4, r0, 0x80
    or r3, r3, r4
    stb r2, r3, 0
immediate_done:
    jal r0, next

# Word: ; ( -- )  IMMEDIATE, finish current definition
.text
    .align 2
head_semicolon:
    .word head_compile_only
    .byte 0xA1  # compile-only
    .ascii ";"
    .align 2
xt_semicolon:
    .word semicolon_word
semicolon_word:
    # CF: every opened control structure must be resolved before ';'
    lui r1, %hi(var_cf_sp)
    addi r1, r1, %lo(var_cf_sp)
    ldw r1, r1, 0
    bne r1, r0, cf_error      # dangling IF/BEGIN/WHILE -> abort
    # Reveal the definition: clear the smudge bit ':' set (none after :NONAME)
    lui r1, %hi(var_smudged)
    addi r1, r1, %lo(var_smudged)
    ldw r2, r1, 0
    beq r2, r0, semicolon_revealed
    ldbu r3, r2, 4
    addi r4, r0, -65          # ~0x40
    and r3, r3, r4
    stb r2, r3, 4
    stw r1, r0, 0
    add r12, r2, r0           # the revealed header replaces whatever the cache held for its name
    lui r5, %hi(var_compilation_wid)
    addi r5, r5, %lo(var_compilation_wid)
    ldw r5, r5, 0
    jal r31, dict_cache_add
semicolon_revealed:
    # Compile EXIT
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # HERE
    lui r3, %hi(xt_exit)
    addi r3, r3, %lo(xt_exit)
    stw r2, r3, 0
    addi r2, r2, 4
    stw r1, r2, 0      # HERE += 4

    # STATE := 0
    lui r4, %hi(var_state)
    addi r4, r4, %lo(var_state)
    stw r4, r0, 0
    jal r0, next

# Word: : ( -- )  IMMEDIATE, start a new colon definition
.text
    .align 2
head_colon:
    .word head_semicolon
    .byte 1                # not IMMEDIATE (6.1.0450): inside a definition ':' is compiled, so
    .ascii ":"             # : NOP : POSTPONE ; IMMEDIATE ; makes a defining word
    .align 2
xt_colon:
    .word colon_word
colon_word:
    # Parse next name directly (similar to WORD but no stack effect)
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0           # r1 = SOURCE base
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0           # #TIB
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0           # >IN

colon_skip:
    bge r4, r2, colon_noname  # no name available
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 32         # a control character delimits too (3.4.1.1)
    bltu r7, r6, colon_found
    addi r4, r4, 1
    jal r0, colon_skip

colon_found:
    add r11, r1, r4         # start addr
    add r12, r4, r0         # start index

colon_scan:
    bge r4, r2, colon_end
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 32
    bgeu r7, r6, colon_end
    addi r4, r4, 1
    jal r0, colon_scan

colon_end:
    sub r13, r4, r12        # len
    stw r3, r4, 0           # update >IN
    beq r13, r0, colon_noname

    # A name is at most 31 characters: the length byte keeps its top
    # three bits for the flags.  A longer one is refused (-19, 3.3.1.2),
    # not cut short, which would make two names one
    addi r19, r0, 31
    bgeu r19, r13, colon_len_ok
    addi r1, r0, -19          # definition name too long
    jal r0, throw_r1
colon_len_ok:
    # Build counted string in word_buf (uppercased)
    lui r14, %hi(word_buf)
    addi r14, r14, %lo(word_buf)
    stb r14, r13, 0
    addi r15, r14, 1        # dest pointer
    add r16, r11, r0        # src pointer
    add r17, r0, r0         # i = 0

colon_copy_loop:
    bge r17, r13, colon_copy_done
    ldbu r18, r16, 0
    addi r19, r0, 97        # 'a'
    blt r18, r19, colon_no_upper
    addi r19, r0, 122       # 'z'
    bgt r18, r19, colon_no_upper
    addi r18, r18, -32      # uppercase
colon_no_upper:
    stb r15, r18, 0
    addi r15, r15, 1
    addi r16, r16, 1
    addi r17, r17, 1
    jal r0, colon_copy_loop

colon_copy_done:
    # Bounds check for header + codeword
    lui r20, %hi(var_here)
    addi r20, r20, %lo(var_here)
    ldw r21, r20, 0         # start HERE
    addi r22, r21, 4        # link cell
    addi r22, r22, 1        # length byte
    add r22, r22, r13       # name bytes
    addi r23, r22, 3
    addi r24, r0, -4
    and r22, r23, r24       # align to 4
    addi r22, r22, 4        # codeword
    lui r25, %hi(user_dictionary_end)
    addi r25, r25, %lo(user_dictionary_end)
    bltu r25, r22, colon_overflow

    # HERE pointer
    lui r3, %hi(var_here)
    addi r3, r3, %lo(var_here)
    ldw r4, r3, 0       # r4 = HERE
    add r12, r4, r0     # remember header start

    # Link — use compilation wordlist indirection
    lui r5, %hi(var_compilation_wid)
    addi r5, r5, %lo(var_compilation_wid)
    ldw r5, r5, 0       # r5 = wid (pointer to head cell)
    ldw r6, r5, 0       # previous head of compilation wordlist
    stw r4, r6, 0
    addi r4, r4, 4

    # Length byte: a name keeps at most 31 characters; bit 6 hides the word
    # until ';' (smudge), so the body can call the previous definition of the
    # same name and an aborted definition is never found
    addi r7, r0, 31
    bgeu r7, r13, colon_name_len_ok
    add r13, r7, r0
colon_name_len_ok:
    addi r2, r13, 0x40
    stb r4, r2, 0
    addi r4, r4, 1
    lui r7, %hi(var_smudged)
    addi r7, r7, %lo(var_smudged)
    stw r7, r12, 0      # the header ';' reveals

    # Copy name characters from word_buf+1
    addi r8, r14, 1     # src = word_buf+1
    add r9, r0, r0      # i = 0
colon_header_copy:
    bge r9, r13, colon_header_done
    ldbu r10, r8, 0
    stb r4, r10, 0
    addi r4, r4, 1
    addi r8, r8, 1
    addi r9, r9, 1
    jal r0, colon_header_copy
colon_header_done:
    # Align to 4-byte boundary
    addi r10, r0, 3
    add r4, r4, r10
    addi r10, r0, -4
    and r4, r4, r10

    # Codeword = DOCOL
    lui r11, %hi(docol_word)
    addi r11, r11, %lo(docol_word)
    stw r4, r11, 0
    lui r13, %hi(var_current_xt)
    addi r13, r13, %lo(var_current_xt)
    stw r13, r4, 0      # the XT RECURSE compiles
    addi r4, r4, 4

    # Update HERE and compilation wordlist head
    stw r3, r4, 0       # HERE = body start
    lui r11, %hi(var_noname_last)
    addi r11, r11, %lo(var_noname_last)
    stw r11, r0, 0         # the newest definition has a name
    stw r5, r12, 0      # [wid] = new header
    jal r31, dict_cache_add

    # Enter compile state
    lui r13, %hi(var_state)
    addi r13, r13, %lo(var_state)
    addi r14, r0, 1
    stw r13, r14, 0

    # CF: reset control-flow validation stack for the new definition
    lui r13, %hi(var_cf_sp)
    addi r13, r13, %lo(var_cf_sp)
    stw r13, r0, 0

colon_done:
    jal r0, next
colon_noname:
    addi r1, r0, -16          # zero-length name: no name to define
    jal r0, throw_r1
colon_overflow:
    addi r1, r0, -8           # dictionary overflow
    jal r0, throw_r1

# Word: IF ( -- patch ) IMMEDIATE
.text
    .align 2
head_if:
    .word head_colon
    .byte 0xA2  # compile-only
    .ascii "IF"
    .align 2
xt_if:
    .word if_word
if_word:
    addi r3, r0, 1            # CF: push ORIG (IF opens a forward branch)
    jal r31, cf_push
    # HERE
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    # Compile 0BRANCH XT
    lui r3, %hi(xt_0branch)
    addi r3, r3, %lo(xt_0branch)
    stw r2, r3, 0
    addi r2, r2, 4
    # Placeholder
    stw r2, r0, 0
    addi r2, r2, 4
    stw r1, r2, 0          # HERE = r2
    # Push patch address (offset cell)
    addi r4, r2, -4
    addi r28, r28, -4
    stw r28, r4, 0
if_done:
    jal r0, next

# Word: ELSE ( patch -- patch2 ) IMMEDIATE
.text
    .align 2
head_else:
    .word head_if
    .byte 0xA4  # compile-only
    .ascii "ELSE"
    .align 2
xt_else:
    .word else_word
else_word:
    addi r3, r0, 1            # CF: ELSE consumes the IF's ORIG ...
    jal r31, cf_pop_expect
    addi r3, r0, 1            # ... and opens a new ORIG
    jal r31, cf_push
    ldw r4, r28, 0     # old patch addr
    addi r28, r28, 4

    # current HERE
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0

    # Compile BRANCH with placeholder
    lui r3, %hi(xt_branch)
    addi r3, r3, %lo(xt_branch)
    stw r2, r3, 0
    addi r2, r2, 4
    stw r2, r0, 0      # placeholder
    addi r2, r2, 4
    stw r1, r2, 0      # update HERE

    # Patch old IF to jump here (after branch placeholder)
    addi r5, r2, 0     # target = new HERE
    addi r6, r4, 4
    sub r5, r5, r6     # offset
    stw r4, r5, 0

    # Push new patch address (branch placeholder)
    addi r7, r2, -4
    addi r28, r28, -4
    stw r28, r7, 0
else_done:
    jal r0, next

# Word: THEN ( patch -- ) IMMEDIATE
.text
    .align 2
head_then:
    .word head_else
    .byte 0xA4  # compile-only
    .ascii "THEN"
    .align 2
xt_then:
    .word then_word
then_word:
    addi r3, r0, 1            # CF: THEN resolves an ORIG (IF/ELSE/WHILE)
    jal r31, cf_pop_expect
    ldw r4, r28, 0     # patch addr
    addi r28, r28, 4
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # target = HERE
    addi r3, r4, 4
    sub r2, r2, r3     # offset = target - (patch+4)
    stw r4, r2, 0
then_done:
    jal r0, next

# Word: BEGIN ( -- addr ) IMMEDIATE
.text
    .align 2
head_begin:
    .word head_then
    .byte 0xA5  # compile-only
    .ascii "BEGIN"
    .align 2
xt_begin:
    .word begin_word
begin_word:
    addi r3, r0, 2            # CF: push DEST (BEGIN is a backward target)
    jal r31, cf_push
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0
    addi r28, r28, -4
    stw r28, r2, 0
begin_done:
    jal r0, next

# Word: AGAIN ( addr -- ) IMMEDIATE
.text
    .align 2
head_again:
    .word head_begin
    .byte 0xA5  # compile-only
    .ascii "AGAIN"
    .align 2
xt_again:
    .word again_word
again_word:
    addi r3, r0, 2            # CF: AGAIN closes a BEGIN (DEST)
    jal r31, cf_pop_expect
    ldw r4, r28, 0     # target addr (begin)
    addi r28, r28, 4
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # HERE
    lui r3, %hi(xt_branch)
    addi r3, r3, %lo(xt_branch)
    stw r2, r3, 0
    addi r2, r2, 4
    # offset back
    addi r5, r2, 4     # patch addr +4
    sub r5, r4, r5     # offset = target - (patch+4)
    stw r2, r5, 0
    addi r2, r2, 4
    stw r1, r2, 0
again_done:
    jal r0, next

# Word: UNTIL ( addr -- ) IMMEDIATE
.text
    .align 2
head_until:
    .word head_again
    .byte 0xA5  # compile-only
    .ascii "UNTIL"
    .align 2
xt_until:
    .word until_word
until_word:
    addi r3, r0, 2            # CF: UNTIL closes a BEGIN (DEST)
    jal r31, cf_pop_expect
    ldw r4, r28, 0     # begin addr
    addi r28, r28, 4
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # HERE
    lui r3, %hi(xt_0branch)
    addi r3, r3, %lo(xt_0branch)
    stw r2, r3, 0
    addi r2, r2, 4
    addi r5, r2, 4
    sub r5, r4, r5
    stw r2, r5, 0
    addi r2, r2, 4
    stw r1, r2, 0
until_done:
    jal r0, next

# Word: WHILE ( dest -- orig dest ) IMMEDIATE (6.1.2430: the forward reference goes UNDER the loop start)
.text
    .align 2
head_while:
    .word head_until
    .byte 0xA5  # compile-only
    .ascii "WHILE"
    .align 2
xt_while:
    .word while_word
while_word:
    addi r3, r0, 2            # CF: WHILE consumes the BEGIN's DEST ...
    jal r31, cf_pop_expect
    addi r3, r0, 1            # ... pushes ORIG (forward exit patch) under it ...
    jal r31, cf_push
    addi r3, r0, 2            # ... and re-pushes DEST (begin) on top
    jal r31, cf_push
    ldw r4, r28, 0     # begin addr
    addi r28, r28, 4   # pop begin
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # HERE
    lui r3, %hi(xt_0branch)
    addi r3, r3, %lo(xt_0branch)
    stw r2, r3, 0
    addi r2, r2, 4
    stw r2, r0, 0      # placeholder
    addi r2, r2, 4
    stw r1, r2, 0      # HERE update
    # push patch then begin (stack: orig dest), so a second WHILE nests and
    # REPEAT ... ELSE/THEN resolves the first; it used to be (begin patch),
    # and BEGIN .. WHILE .. WHILE .. REPEAT .. ELSE .. THEN compiled garbage
    addi r5, r2, -4
    addi r28, r28, -4
    stw r28, r5, 0     # patch (orig)
    addi r28, r28, -4
    stw r28, r4, 0     # begin (dest)
while_done:
    jal r0, next

# Word: REPEAT ( orig dest -- ) IMMEDIATE
.text
    .align 2
head_repeat:
    .word head_while
    .byte 0xA6  # compile-only
    .ascii "REPEAT"
    .align 2
xt_repeat:
    .word repeat_word
repeat_word:
    addi r3, r0, 2            # CF: REPEAT closes the BEGIN's DEST ...
    jal r31, cf_pop_expect
    addi r3, r0, 1            # ... and resolves the WHILE's ORIG under it
    jal r31, cf_pop_expect
    ldw r4, r28, 0     # begin addr (dest)
    ldw r5, r28, 4     # patch addr (orig)
    addi r28, r28, 8
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0      # HERE
    # Compile BRANCH back to begin
    lui r3, %hi(xt_branch)
    addi r3, r3, %lo(xt_branch)
    stw r2, r3, 0
    addi r2, r2, 4
    addi r6, r2, 4
    sub r6, r4, r6
    stw r2, r6, 0
    addi r2, r2, 4
    stw r1, r2, 0
    # Patch forward placeholder to HERE
    addi r7, r5, 4
    sub r7, r2, r7
    stw r5, r7, 0
repeat_done:
    jal r0, next

# ----------------------------------------------------------------------
# Control-flow balance validation (compile-time)
# A parallel typed stack kept in lockstep with the data-stack address
# passing used by IF/ELSE/THEN/BEGIN/AGAIN/UNTIL/WHILE/REPEAT. Tags:
#   1 = ORIG  (unresolved forward branch: IF / ELSE / WHILE patch)
#   2 = DEST  (backward target: BEGIN / WHILE begin)
#   3 = DO-SYS (DO / ?DO, closed by LOOP / +LOOP)
# Consumers verify the tag; ':' resets depth, ';' requires it back to 0.
# On any imbalance: -22 THROW (matching gforth strictness); past 1024 open
# constructs, -52.
# Call with jal r31; clobbers r3-r7. r3 = tag for push/pop-expect.
# ----------------------------------------------------------------------
cf_push:
    lui  r4, %hi(var_cf_sp)
    addi r4, r4, %lo(var_cf_sp)
    ldw  r5, r4, 0            # sp
    addi r6, r0, 1024
    bge  r5, r6, cf_overflow  # too deeply nested
    lui  r6, %hi(cf_stack)
    addi r6, r6, %lo(cf_stack)
    add  r6, r6, r5
    stb  r6, r3, 0            # cf_stack[sp] = tag
    addi r5, r5, 1
    stw  r4, r5, 0            # cf_sp = sp + 1
    jalr r0, r31, 0

cf_pop_expect:
    lui  r4, %hi(var_cf_sp)
    addi r4, r4, %lo(var_cf_sp)
    ldw  r5, r4, 0            # sp
    beq  r5, r0, cf_error     # underflow: closer without opener
    addi r5, r5, -1
    stw  r4, r5, 0            # cf_sp = sp - 1
    lui  r6, %hi(cf_stack)
    addi r6, r6, %lo(cf_stack)
    add  r6, r6, r5
    ldbu r7, r6, 0            # tag
    bne  r7, r3, cf_error     # wrong construct type
    jalr r0, r31, 0

cf_overflow:
    stw  r4, r0, 0            # cf_sp = 0
    addi r1, r0, -52          # control-flow stack overflow
    jal  r0, throw_r1
cf_error:
    # Reset the validation stack and THROW; QUIT-HOOK reports it if no
    # CATCH takes it
    lui  r4, %hi(var_cf_sp)
    addi r4, r4, %lo(var_cf_sp)
    stw  r4, r0, 0            # cf_sp = 0
    addi r1, r0, -22           # control structure mismatch
    jal  r0, throw_r1

# Word: XOR ( a b -- a^b )
.text
    .align 2
head_xor:
    .word head_repeat
    .byte 3
    .ascii "XOR"
    .align 2
xt_xor:
    .word xor_word
xor_word:
    ldw r1, r28, 0
    ldw r2, r28, 4
    xor r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: INVERT ( x -- ~x )
.text
    .align 2
head_invert:
    .word head_xor
    .byte 6
    .ascii "INVERT"
    .align 2
xt_invert:
    .word invert_word
invert_word:
    ldw r1, r28, 0
    addi r2, r0, -1    # r2 = 0xFFFFFFFF
    xor r1, r1, r2     # bitwise NOT (full 32-bit)
    stw r28, r1, 0
    jal r0, next

# Word: 0= ( x -- flag )
.text
    .align 2
head_zero_equal:
    .word head_invert
    .byte 2
    .ascii "0="
    .align 2
xt_zero_equal:
    .word zero_equal_word
zero_equal_word:
    ldw r1, r28, 0
    addi r2, r0, 0
    beq r1, r0, zero_equal_set
    jal r0, zero_equal_push
zero_equal_set:
    addi r2, r0, -1   # true is all ones (Forth 2012)
zero_equal_push:
    stw r28, r2, 0
    jal r0, next

# Word: 0< ( x -- flag ) signed
.text
    .align 2
head_zero_less:
    .word head_zero_equal
    .byte 2
    .ascii "0<"
    .align 2
xt_zero_less:
    .word zero_less_word
zero_less_word:
    ldw r1, r28, 0
    addi r2, r0, 0
    blt r1, r0, zero_less_set
    jal r0, zero_less_push
zero_less_set:
    addi r2, r0, -1   # true is all ones (Forth 2012)
zero_less_push:
    stw r28, r2, 0
    jal r0, next

# Word: > ( a b -- flag ) signed
.text
    .align 2
head_greater:
    .word head_zero_less
    .byte 1
    .ascii ">"
    .align 2
xt_greater:
    .word greater_word
greater_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    addi r3, r0, 0
    blt r1, r2, greater_set
    jal r0, greater_push
greater_set:
    addi r3, r0, -1   # true is all ones (Forth 2012)
greater_push:
    addi r28, r28, 4
    stw r28, r3, 0
    jal r0, next

# Word: <> ( a b -- flag )
.text
    .align 2
head_not_equals:
    .word head_greater
    .byte 2
    .ascii "<>"
    .align 2
xt_not_equals:
    .word not_equals_word
not_equals_word:
    ldw r1, r28, 0
    ldw r2, r28, 4
    addi r3, r0, -1   # true is all ones (Forth 2012)
    bne r1, r2, not_equals_push
    addi r3, r0, 0
not_equals_push:
    addi r28, r28, 4
    stw r28, r3, 0
    jal r0, next

# Word: / ( a b -- a/b ) signed
.text
    .align 2
head_div:
    .word head_not_equals
    .byte 1
    .ascii "/"
    .align 2
xt_div:
    .word div_word
div_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    jal r31, div_check # a zero divisor THROWs -10, MIN-N -1 / -11 (9.3.5)
    div r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: MOD ( a b -- a mod b )
.text
    .align 2
head_mod:
    .word head_div
    .byte 3
    .ascii "MOD"
    .align 2
xt_mod:
    .word mod_word
mod_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    beq r1, r0, div_zero   # (MIN-N -1 MOD is 0: the remainder is in range)
    rem r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: /MOD ( a b -- rem quot )
.text
    .align 2
head_divmod:
    .word head_mod
    .byte 4
    .ascii "/MOD"
    .align 2
xt_divmod:
    .word divmod_word
divmod_word:
    ldw r1, r28, 0     # b
    ldw r2, r28, 4     # a
    jal r31, div_check
    div r3, r2, r1     # quot
    rem r4, r2, r1     # rem
    stw r28, r3, 0     # replace top with quot
    stw r28, r4, 4     # second slot with rem
    jal r0, next

# The machine's DIV never traps (docs/SPEC.md 4.1): x/0 is -1 and
# MIN-N/-1 is MIN-N.  For the dividing words those are the ambiguous
# conditions of a zero divisor and a quotient out of range, which a
# system with the Exception word set reports as -10 and -11 (9.3.5).
# div_check: r1 the divisor, r2 the dividend; returns through r31.
div_check:
    beq r1, r0, div_zero
    addi r5, r0, -1
    bne r1, r5, div_check_ok
    lui r5, 0x80000
    beq r2, r5, div_range
div_check_ok:
    jalr r0, r31, 0
div_zero:
    addi r1, r0, -10
    jal r0, throw_r1
div_range:
    addi r1, r0, -11
    jal r0, throw_r1

# Word: DEPTH ( -- n )
.text
    .align 2
head_depth:
    .word head_divmod
    .byte 5
    .ascii "DEPTH"
    .align 2
xt_depth:
    .word depth_word
depth_word:
    lui r1, %hi(dstack_top)
    addi r1, r1, %lo(dstack_top)
    sub r2, r1, r28
    srai r2, r2, 2
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: DSP@ ( -- addr ) return data stack pointer
.text
    .align 2
head_dsp_fetch:
    .word head_depth
    .byte 4
    .ascii "DSP@"
    .align 2
xt_dsp_fetch:
    .word dsp_fetch_word
dsp_fetch_word:
    add r1, r28, r0     # save DSP
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: DSTKTOP ( -- addr ) address of data stack top
.text
    .align 2
head_dstack_top:
    .word head_dsp_fetch
    .byte 7
    .ascii "DSTKTOP"
    .align 2
xt_dstack_top:
    .word dstack_top_word
dstack_top_word:
    lui r1, %hi(dstack_top)
    addi r1, r1, %lo(dstack_top)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: C! ( c addr -- ) store byte
.text
    .align 2
head_cstore:
    .word head_dstack_top
    .byte 2
    .ascii "C!"
    .align 2
xt_cstore:
    .word cstore_word
cstore_word:
    ldw r1, r28, 0     # addr
    ldw r2, r28, 4     # c
    addi r28, r28, 8   # pop both
    stb r1, r2, 0      # *addr = c (byte)
    jal r0, next

# Word: LSHIFT ( x n -- x<<n )
.text
    .align 2
head_lshift:
    .word head_cstore
    .byte 6
    .ascii "LSHIFT"
    .align 2
xt_lshift:
    .word lshift_word
lshift_word:
    ldw r1, r28, 0     # n
    ldw r2, r28, 4     # x
    sll r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: RSHIFT ( x n -- x>>n ) logical
.text
    .align 2
head_rshift:
    .word head_lshift
    .byte 6
    .ascii "RSHIFT"
    .align 2
xt_rshift:
    .word rshift_word
rshift_word:
    ldw r1, r28, 0     # n
    ldw r2, r28, 4     # x
    srl r2, r2, r1
    addi r28, r28, 4
    stw r28, r2, 0
    jal r0, next

# Word: NEGATE ( n -- -n )
.text
    .align 2
head_negate:
    .word head_rshift
    .byte 6
    .ascii "NEGATE"
    .align 2
xt_negate:
    .word negate_word
negate_word:
    ldw r1, r28, 0
    sub r1, r0, r1
    stw r28, r1, 0
    jal r0, next

# Word: 1+ ( n -- n+1 )
.text
    .align 2
head_one_plus:
    .word head_negate
    .byte 2
    .ascii "1+"
    .align 2
xt_one_plus:
    .word one_plus_word
one_plus_word:
    ldw r1, r28, 0
    addi r1, r1, 1
    stw r28, r1, 0
    jal r0, next

# Word: 1- ( n -- n-1 )
.text
    .align 2
head_one_minus:
    .word head_one_plus
    .byte 2
    .ascii "1-"
    .align 2
xt_one_minus:
    .word one_minus_word
one_minus_word:
    ldw r1, r28, 0
    addi r1, r1, -1
    stw r28, r1, 0
    jal r0, next

# Word: PROMPTS-ON ( -- ) enable interactive prompts
.text
    .align 2
head_prompts_on:
    .word head_one_minus
    .byte 10
    .ascii "PROMPTS-ON"
    .align 2
xt_prompts_on:
    .word prompts_on_word
prompts_on_word:
    lui r1, %hi(var_prompt_enabled)
    addi r1, r1, %lo(var_prompt_enabled)
    lui r2, %hi(var_tty)
    addi r2, r2, %lo(var_tty)
    ldw r2, r2, 0              # a terminal's: a program read from a file or a pipe has none
    stw r1, r2, 0
    jal r0, next

# Word: (DO) ( limit start -- ) runtime for DO
# Word: (DOES>) (Internal) - runtime for DOES>
# Called during defining word execution. Patches LATEST word for DOES> behavior.
# IP points to the does-thread (the XTs after DOES> in the defining word).
.text
    .align 2
xt_does_runtime:
    .word does_runtime_word
does_runtime_word:
    # Find latest word's XT address (via compilation wordlist)
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0          # r1 = wid (pointer to head cell)
    ldw r2, r1, 0          # r2 = latest header in compilation wordlist
    ldbu r3, r2, 4         # length byte (with possible IMMEDIATE/smudge flags)
    addi r4, r0, 0x1F
    and r3, r3, r4         # mask off the flag bits
    addi r3, r3, 5         # skip: link(4) + len(1) + name_len
    add r3, r2, r3         # past end of name
    addi r3, r3, 3         # align up
    addi r4, r0, -4
    and r3, r3, r4         # r3 = XT address
    # Patch code field to dodoes
    lui r4, %hi(dodoes)
    addi r4, r4, %lo(dodoes)
    stw r3, r4, 0          # XT[0] = dodoes
    # Store does-thread address (current IP) into does-cell at XT+4
    stw r3, r26, 4         # XT[4] = does-thread address
    # EXIT: pop IP from return stack (don't execute the does-thread now)
    ldw r26, r27, 0
    addi r27, r27, 4
    jal r0, next

# Word: (S") (Internal) - runtime for string literals
# Reads inline [length][string...padded] from IP, pushes ( c-addr u )
.text
    .align 2
xt_sliteral:
    .word sliteral_word
sliteral_word:
    ldw r1, r26, 0         # r1 = length (from inline cell)
    addi r2, r26, 4        # r2 = string start (IP + 4)
    # Advance IP past length cell + padded string
    addi r3, r1, 3         # round up to 4-byte boundary
    addi r4, r0, -4
    and r3, r3, r4         # r3 = padded string length
    addi r26, r26, 4       # skip length cell
    add r26, r26, r3       # skip string data
    # Push ( c-addr u )
    addi r28, r28, -4
    stw r28, r2, 0         # push c-addr
    addi r28, r28, -4
    stw r28, r1, 0         # push u (length, TOS)
    jal r0, next

# Pushes limit then index onto return stack
.text
    .align 2
head_do_runtime:
    .word head_prompts_on
    .byte 4
    .ascii "(DO)"
    .align 2
xt_do_runtime:
    .word do_runtime_word
do_runtime_word:
    ldw r1, r28, 4         # r1 = limit (second on stack)
    ldw r2, r28, 0         # r2 = start/index (top of stack)
    addi r28, r28, 8       # pop both
    addi r27, r27, -4
    stw r27, r1, 0         # push limit onto return stack
    addi r27, r27, -4
    stw r27, r2, 0         # push index onto return stack
    jal r0, next

# Word: (LOOP) ( -- ) runtime for LOOP, inline offset follows
# Increments index by 1. If boundary crossed, exit loop.
.text
    .align 2
head_loop_runtime:
    .word head_do_runtime
    .byte 6
    .ascii "(LOOP)"
    .align 2
xt_loop_runtime:
    .word loop_runtime_word
loop_runtime_word:
    ldw r1, r27, 0         # r1 = index
    ldw r2, r27, 4         # r2 = limit
    sub r3, r1, r2         # r3 = old_index - limit
    addi r4, r1, 1         # r4 = new_index = index + 1
    sub r5, r4, r2         # r5 = new_index - limit
    xor r6, r3, r5         # sign-flip test
    slt r6, r6, r0         # r6 = 1 if sign bit set (boundary crossed)
    bne r6, r0, loop_exit
    # Continue loop: store new index, branch back
    stw r27, r4, 0         # update index on return stack
    ldw r1, r26, 0         # load offset
    addi r26, r26, 4       # skip offset cell
    add r26, r26, r1       # IP += offset (branch back)
    jal r0, next
loop_exit:
    # Exit loop: drop loop params from return stack, skip offset
    addi r27, r27, 8       # drop index and limit
    addi r26, r26, 4       # skip offset cell
    jal r0, next

# Word: (+LOOP) ( n -- ) runtime for +LOOP, inline offset follows
# Adds n to index. If boundary crossed, exit loop.
.text
    .align 2
head_ploop_runtime:
    .word head_loop_runtime
    .byte 7
    .ascii "(+LOOP)"
    .align 2
xt_ploop_runtime:
    .word ploop_runtime_word
ploop_runtime_word:
    ldw r7, r28, 0         # r7 = increment n
    addi r28, r28, 4       # pop n
    ldw r1, r27, 0         # r1 = index
    ldw r2, r27, 4         # r2 = limit
    # The loop ends when the index crosses the boundary between limit-1
    # and limit (6.1.0140): with x = index - limit taken as unsigned, a
    # step n >= 0 that carries out of x + n, or a step n < 0 that borrows.
    # (A test of the signs of x and x + n fails once x + n overflows.)
    sub r3, r1, r2         # r3 = x = old_index - limit
    add r4, r1, r7         # r4 = new_index = index + n
    add r5, r3, r7         # r5 = x + n
    blt r7, r0, ploop_down
    sltu r6, r5, r3        # n >= 0: carry
    jal r0, ploop_test
ploop_down:
    sltu r6, r3, r5        # n < 0: borrow
ploop_test:
    bne r6, r0, ploop_exit
    # Continue loop: store new index, branch back
    stw r27, r4, 0         # update index on return stack
    ldw r1, r26, 0         # load offset
    addi r26, r26, 4       # skip offset cell
    add r26, r26, r1       # IP += offset (branch back)
    jal r0, next
ploop_exit:
    # Exit loop: drop loop params from return stack, skip offset
    addi r27, r27, 8       # drop index and limit
    addi r26, r26, 4       # skip offset cell
    jal r0, next

# Word: I ( -- n ) push current loop index to data stack
.text
    .align 2
head_i:
    .word head_ploop_runtime
    .byte 0x21  # compile-only
    .ascii "I"
    .align 2
xt_i:
    .word i_word
i_word:
    ldw r1, r27, 0         # index is at RSP[0]
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: J ( -- n ) push outer loop index to data stack
.text
    .align 2
head_j:
    .word head_i
    .byte 0x21  # compile-only
    .ascii "J"
    .align 2
xt_j:
    .word j_word
j_word:
    ldw r1, r27, 8         # outer index is at RSP[8] (skip inner index + inner limit)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: UNLOOP ( -- ) drop loop params from return stack
.text
    .align 2
head_unloop:
    .word head_j
    .byte 0x26  # compile-only
    .ascii "UNLOOP"
    .align 2
xt_unloop:
    .word unloop_word
unloop_word:
    addi r27, r27, 8       # drop index and limit from return stack
    jal r0, next

# Word: DO ( -- addr ) IMMEDIATE compile-time
# Compiles (DO) xt, pushes HERE as loop-back target
.text
    .align 2
head_do:
    .word head_unloop
    .byte 0xA2  # compile-only
    .ascii "DO"
    .align 2
xt_do:
    .word do_word
do_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    lui r3, %hi(xt_do_runtime)
    addi r3, r3, %lo(xt_do_runtime)
    stw r2, r3, 0          # compile (DO) xt
    addi r2, r2, 4
    stw r1, r2, 0          # update HERE
    # Save current leave-list head, reset for this loop
    lui r4, %hi(var_leave_list)
    addi r4, r4, %lo(var_leave_list)
    ldw r5, r4, 0          # r5 = old leave-list head
    stw r4, r0, 0          # var_leave_list = 0 (empty for new loop)
    addi r28, r28, -4
    stw r28, r5, 0         # push old leave-list head
    addi r28, r28, -4
    stw r28, r2, 0         # push HERE (loop-back target)
    addi r3, r0, 3         # DO-SYS, for LOOP / +LOOP to find
    jal r31, cf_push
do_done:
    jal r0, next

# Word: LOOP ( addr -- ) IMMEDIATE compile-time
# Compiles (LOOP) xt + backward offset to loop-back target
.text
    .align 2
head_loop:
    .word head_do
    .byte 0xA4  # compile-only
    .ascii "LOOP"
    .align 2
xt_loop:
    .word loop_word
loop_word:
    addi r3, r0, 3         # a DO or ?DO must be open
    jal r31, cf_pop_expect
    ldw r4, r28, 0         # r4 = loop-back target addr
    ldw r10, r28, 4        # r10 = old leave-list head (saved by DO)
    addi r28, r28, 8       # pop both
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    lui r3, %hi(xt_loop_runtime)
    addi r3, r3, %lo(xt_loop_runtime)
    stw r2, r3, 0          # compile (LOOP) xt
    addi r2, r2, 4         # r2 = offset cell addr
    addi r5, r2, 4         # r5 = offset cell addr + 4
    sub r5, r4, r5         # offset = target - (offset_cell + 4)
    stw r2, r5, 0          # compile offset
    addi r2, r2, 4
    stw r1, r2, 0          # update HERE; r2 = new HERE (past LOOP)
    # Patch all LEAVE forward branches from var_leave_list
    lui r8, %hi(var_leave_list)
    addi r8, r8, %lo(var_leave_list)
    ldw r9, r8, 0          # r9 = current leave-list head
loop_patch_leaves:
    beq r9, r0, loop_patch_done
    ldw r5, r9, 0          # r5 = next link from placeholder
    addi r6, r9, 4         # r6 = patch_addr + 4
    sub r6, r2, r6         # offset = HERE - (patch_addr + 4)
    stw r9, r6, 0          # overwrite placeholder with real offset
    add r9, r5, r0         # advance to next
    jal r0, loop_patch_leaves
loop_patch_done:
    # Restore outer loop's leave-list
    stw r8, r10, 0         # var_leave_list = old head
loop_done:
    jal r0, next

# Word: +LOOP ( addr -- ) IMMEDIATE compile-time
# Compiles (+LOOP) xt + backward offset to loop-back target
.text
    .align 2
head_ploop:
    .word head_loop
    .byte 0xA5  # compile-only
    .ascii "+LOOP"
    .align 2
xt_ploop:
    .word ploop_word
ploop_word:
    addi r3, r0, 3         # a DO or ?DO must be open
    jal r31, cf_pop_expect
    ldw r4, r28, 0         # r4 = loop-back target addr
    ldw r10, r28, 4        # r10 = old leave-list head (saved by DO)
    addi r28, r28, 8       # pop both
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    lui r3, %hi(xt_ploop_runtime)
    addi r3, r3, %lo(xt_ploop_runtime)
    stw r2, r3, 0          # compile (+LOOP) xt
    addi r2, r2, 4         # r2 = offset cell addr
    addi r5, r2, 4         # r5 = offset cell addr + 4
    sub r5, r4, r5         # offset = target - (offset_cell + 4)
    stw r2, r5, 0          # compile offset
    addi r2, r2, 4
    stw r1, r2, 0          # update HERE; r2 = new HERE (past +LOOP)
    # Patch all LEAVE forward branches from var_leave_list
    lui r8, %hi(var_leave_list)
    addi r8, r8, %lo(var_leave_list)
    ldw r9, r8, 0          # r9 = current leave-list head
ploop_patch_leaves:
    beq r9, r0, ploop_patch_done
    ldw r5, r9, 0          # r5 = next link from placeholder
    addi r6, r9, 4         # r6 = patch_addr + 4
    sub r6, r2, r6         # offset = HERE - (patch_addr + 4)
    stw r9, r6, 0          # overwrite placeholder with real offset
    add r9, r5, r0         # advance to next
    jal r0, ploop_patch_leaves
ploop_patch_done:
    # Restore outer loop's leave-list
    stw r8, r10, 0         # var_leave_list = old head
ploop_done:
    jal r0, next

# Word: LEAVE ( -- ) IMMEDIATE compile-time
# Compiles UNLOOP + BRANCH + placeholder offset, chains into leave-list
.text
    .align 2
head_leave:
    .word head_ploop
    .byte 0xA5  # compile-only
    .ascii "LEAVE"
    .align 2
xt_leave:
    .word leave_word
leave_word:
    # A DO or ?DO must be open, below whatever IFs LEAVE is inside
    lui r4, %hi(var_cf_sp)
    addi r4, r4, %lo(var_cf_sp)
    ldw r5, r4, 0
    lui r6, %hi(cf_stack)
    addi r6, r6, %lo(cf_stack)
    addi r7, r0, 3            # DO-SYS
leave_find_do:
    beq r5, r0, cf_error      # none: LEAVE outside a loop
    addi r5, r5, -1
    add r3, r6, r5
    ldbu r3, r3, 0
    bne r3, r7, leave_find_do
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    # Compile xt_unloop at HERE
    lui r3, %hi(xt_unloop)
    addi r3, r3, %lo(xt_unloop)
    stw r2, r3, 0          # [HERE] = xt_unloop
    # Compile xt_branch at HERE+4
    lui r3, %hi(xt_branch)
    addi r3, r3, %lo(xt_branch)
    stw r2, r3, 4          # [HERE+4] = xt_branch
    # HERE+8 = offset placeholder cell
    addi r4, r2, 8         # r4 = address of placeholder cell
    # Chain into var_leave_list: placeholder stores old head, variable gets new head
    lui r6, %hi(var_leave_list)
    addi r6, r6, %lo(var_leave_list)
    ldw r5, r6, 0          # r5 = old leave-list head
    stw r4, r5, 0          # [placeholder] = old head (forward link)
    stw r6, r4, 0          # var_leave_list = this placeholder addr
    # Update HERE past the 3 cells
    addi r2, r2, 12
    stw r1, r2, 0          # update HERE
leave_done:
    jal r0, next

# Word: CREATE ( "name" -- ) parse name, build header with docreate
.text
    .align 2
head_create:
    .word head_leave
    .byte 6
    .ascii "CREATE"
    .align 2
xt_create:
    .word create_word
create_word:
    # Parse next name (same logic as colon_word)
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0
create_skip:
    bge r4, r2, create_noname
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 32         # a control character delimits too (3.4.1.1)
    bltu r7, r6, create_found
    addi r4, r4, 1
    jal r0, create_skip
create_found:
    add r11, r1, r4
    add r12, r4, r0
create_scan:
    bge r4, r2, create_end
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 32
    bgeu r7, r6, create_end
    addi r4, r4, 1
    jal r0, create_scan
create_end:
    sub r13, r4, r12
    stw r3, r4, 0          # update >IN
    beq r13, r0, create_noname
    # A name is at most 31 characters: the length byte keeps its top
    # three bits for the flags.  A longer one is refused (-19, 3.3.1.2),
    # not cut short, which would make two names one
    addi r19, r0, 31
    bgeu r19, r13, create_len_ok
    addi r1, r0, -19          # definition name too long
    jal r0, throw_r1
create_len_ok:
    # Build counted string in word_buf (uppercased)
    lui r14, %hi(word_buf)
    addi r14, r14, %lo(word_buf)
    stb r14, r13, 0
    addi r15, r14, 1
    add r16, r11, r0
    add r17, r0, r0
create_copy_loop:
    bge r17, r13, create_copy_done
    ldbu r18, r16, 0
    addi r19, r0, 97
    blt r18, r19, create_no_upper
    addi r19, r0, 122
    bgt r18, r19, create_no_upper
    addi r18, r18, -32
create_no_upper:
    stb r15, r18, 0
    addi r15, r15, 1
    addi r16, r16, 1
    addi r17, r17, 1
    jal r0, create_copy_loop
create_copy_done:
    # Bounds check for header + codeword + does-cell
    lui r20, %hi(var_here)
    addi r20, r20, %lo(var_here)
    ldw r21, r20, 0         # start HERE
    addi r22, r21, 4        # link cell
    addi r22, r22, 1        # length byte
    add r22, r22, r13       # name bytes
    addi r23, r22, 3
    addi r24, r0, -4
    and r22, r23, r24       # align to 4
    addi r22, r22, 8        # codeword + does-cell
    lui r25, %hi(user_dictionary_end)
    addi r25, r25, %lo(user_dictionary_end)
    bltu r25, r22, create_overflow

    # HERE pointer
    lui r3, %hi(var_here)
    addi r3, r3, %lo(var_here)
    ldw r4, r3, 0
    add r12, r4, r0        # remember header start
    # Link — use compilation wordlist indirection
    lui r5, %hi(var_compilation_wid)
    addi r5, r5, %lo(var_compilation_wid)
    ldw r5, r5, 0          # r5 = wid (pointer to head cell)
    ldw r6, r5, 0          # previous head
    stw r4, r6, 0
    addi r4, r4, 4
    # Length byte (a name keeps at most 31 characters; see ':')
    addi r7, r0, 31
    bgeu r7, r13, create_name_len_ok
    add r13, r7, r0
create_name_len_ok:
    stb r4, r13, 0
    addi r4, r4, 1
    # Copy name characters from word_buf+1
    addi r8, r14, 1
    add r9, r0, r0
create_header_copy:
    bge r9, r13, create_header_done
    ldbu r10, r8, 0
    stb r4, r10, 0
    addi r4, r4, 1
    addi r8, r8, 1
    addi r9, r9, 1
    jal r0, create_header_copy
create_header_done:
    # Align to 4-byte boundary
    addi r10, r0, 3
    add r4, r4, r10
    addi r10, r0, -4
    and r4, r4, r10
    # Codeword = docreate
    lui r11, %hi(docreate)
    addi r11, r11, %lo(docreate)
    stw r4, r11, 0
    addi r4, r4, 4
    # Reserve does-cell (initialized to 0)
    stw r4, r0, 0
    addi r4, r4, 4
    # Update HERE and compilation wordlist head (no compile state change)
    stw r3, r4, 0          # HERE = after does-cell
    lui r11, %hi(var_noname_last)
    addi r11, r11, %lo(var_noname_last)
    stw r11, r0, 0         # the newest definition has a name
    stw r5, r12, 0         # [wid] = new header
    jal r31, dict_cache_add
create_done:
    jal r0, next
create_noname:
    addi r1, r0, -16          # zero-length name: no name to define
    jal r0, throw_r1
create_overflow:
    addi r1, r0, -8           # dictionary overflow
    jal r0, throw_r1

# Word: DOES> ( -- ) IMMEDIATE compile-time
# Compiles (DOES>) runtime token into current definition
.text
    .align 2
head_does:
    .word head_create
    .byte 0xA5  # compile-only
    .ascii "DOES>"
    .align 2
xt_does:
    .word does_compile_word
does_compile_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    lui r3, %hi(xt_does_runtime)
    addi r3, r3, %lo(xt_does_runtime)
    stw r2, r3, 0          # compile xt_does_runtime at HERE
    addi r2, r2, 4
    stw r1, r2, 0          # update HERE
does_compile_done:
    jal r0, next

# Word: COUNT ( c-addr -- c-addr+1 u ) convert counted string to addr+len
.text
    .align 2
head_count:
    .word head_does
    .byte 5
    .ascii "COUNT"
    .align 2
xt_count:
    .word count_word
count_word:
    ldw r1, r28, 0         # c-addr
    ldbu r2, r1, 0         # length byte
    addi r1, r1, 1         # c-addr + 1
    stw r28, r1, 0         # replace TOS with c-addr+1 (becomes second)
    addi r28, r28, -4
    stw r28, r2, 0         # push length (new TOS)
    jal r0, next

# Word: S" ( -- c-addr u ) IMMEDIATE
# Compile mode: compiles xt_sliteral + length + string data (padded)
# Interpret mode: parses into transient buffer, pushes addr+len
.text
    .align 2
# Word: (S") ( "ccc<quote>" -- ) parse the string and compile it as a literal
# whatever STATE is: the compilation semantics of S" on their own, so ABORT"
# (built on it) still compiles when run under [ ] -- postpone.fs does that
.text
    .align 2
head_squote_c:
    .word head_count
    .byte 4
    .ascii "(S\")"
    .align 2
xt_squote_c:
    .word squote_c_word
squote_c_word:
    jal r0, squote_compile

head_squote:
    .word head_squote_c
    .byte 0x82             # length 2 + IMMEDIATE flag (0x80)
    .ascii "S\""
    .align 2
xt_squote:
    .word squote_word
squote_word:
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r8, r8, 0
    beq r8, r0, squote_interpret
squote_compile:

    # === Compile mode ===
    # Compile xt_sliteral at HERE
    lui r14, %hi(var_here)
    addi r14, r14, %lo(var_here)
    ldw r15, r14, 0        # r15 = HERE
    lui r1, %hi(xt_sliteral)
    addi r1, r1, %lo(xt_sliteral)
    stw r15, r1, 0         # compile xt_sliteral
    addi r15, r15, 4       # advance past xt
    add r16, r15, r0       # r16 = address where length will go (fill later)
    addi r15, r15, 4       # skip length cell (will fill after parsing)

    # Parse from SOURCE: skip one leading space, then copy chars until "
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0          # r2 = #TIB
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0          # r4 = >IN

    # >IN is already past the space after the word: the interpreter consumed it

squote_parse_loop:
    bge r4, r2, squote_end_parse   # end of input
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34        # '"' (ASCII 34)
    beq r6, r7, squote_found_quote
    # Copy char to HERE
    stb r15, r6, 0
    addi r15, r15, 1
    addi r4, r4, 1
    jal r0, squote_parse_loop

squote_found_quote:
    addi r4, r4, 1         # skip past closing "

squote_end_parse:
    # Update >IN
    stw r3, r4, 0

    # Calculate string length: r15 (current) - r16 (length cell) - 4
    sub r1, r15, r16
    addi r1, r1, -4        # r1 = string length
    stw r16, r1, 0         # store length at the reserved cell

    # Pad to 4-byte alignment
    addi r2, r15, 3
    addi r3, r0, -4
    and r15, r2, r3        # r15 = aligned HERE

    # Update HERE
    stw r14, r15, 0
    jal r0, next

    # === Interpret mode ===
squote_interpret:
    # Select transient buffer (alternating between two)
    lui r14, %hi(squote_iwhich)
    addi r14, r14, %lo(squote_iwhich)
    ldw r8, r14, 0
    addi r9, r8, 1
    addi r10, r0, 3
    and r9, r9, r10        # a ring of four (3.3.3.4 asks for two; string.fs holds three at once)
    stw r14, r9, 0
    lui r15, %hi(squote_ibuf0)
    addi r15, r15, %lo(squote_ibuf0)
    addi r10, r0, 256
    mul r10, r8, r10
    add r15, r15, r10      # buffer r8 of the four contiguous ones
    add r16, r15, r0       # r16 = buffer start

    # Parse from SOURCE
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0

    # >IN is already past the space after S": the interpreter consumed it
    addi r17, r16, 256     # the buffer's end
squote_i_loop:
    bge r4, r2, squote_i_end
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34        # '"'
    beq r6, r7, squote_i_quote
    bgeu r15, r17, squote_i_overflow
    stb r15, r6, 0
    addi r15, r15, 1
    addi r4, r4, 1
    jal r0, squote_i_loop
squote_i_overflow:
    addi r1, r0, -18       # longer than the 256 a buffer holds: parsed string overflow
    jal r0, throw_r1
squote_i_quote:
    addi r4, r4, 1         # skip past "
squote_i_end:
    stw r3, r4, 0          # update >IN
    sub r1, r15, r16       # r1 = length
    # Push ( c-addr u )
    addi r28, r28, -4
    stw r28, r16, 0        # push c-addr
    addi r28, r28, -4
    stw r28, r1, 0         # push length
    jal r0, next

# Word: ." ( -- ) IMMEDIATE
# Compile mode: like S" but also compiles xt_type after the string data
# Interpret mode: parse and emit characters immediately
.text
    .align 2
head_dotquote:
    .word head_squote
    .byte 0x82             # length 2 + IMMEDIATE flag (0x80)
    .ascii ".\""
    .align 2
xt_dotquote:
    .word dotquote_word
dotquote_word:
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r8, r8, 0
    beq r8, r0, dotquote_interpret

    # === Compile mode ===
    # Compile xt_sliteral at HERE
    lui r14, %hi(var_here)
    addi r14, r14, %lo(var_here)
    ldw r15, r14, 0        # r15 = HERE
    lui r1, %hi(xt_sliteral)
    addi r1, r1, %lo(xt_sliteral)
    stw r15, r1, 0         # compile xt_sliteral
    addi r15, r15, 4
    add r16, r15, r0       # r16 = length cell address
    addi r15, r15, 4       # skip length cell

    # Parse from SOURCE: skip one leading space, then copy chars until "
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0

    # >IN is already past the space after the word: the interpreter consumed it

dotquote_parse_loop:
    bge r4, r2, dotquote_end_parse
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34        # '"'
    beq r6, r7, dotquote_found_quote
    stb r15, r6, 0
    addi r15, r15, 1
    addi r4, r4, 1
    jal r0, dotquote_parse_loop

dotquote_found_quote:
    addi r4, r4, 1

dotquote_end_parse:
    stw r3, r4, 0          # update >IN

    # Calculate and store string length
    sub r1, r15, r16
    addi r1, r1, -4
    stw r16, r1, 0

    # Pad to 4-byte alignment
    addi r2, r15, 3
    addi r3, r0, -4
    and r15, r2, r3

    # Also compile xt_type after the string data
    lui r1, %hi(xt_type)
    addi r1, r1, %lo(xt_type)
    stw r15, r1, 0
    addi r15, r15, 4

    # Update HERE
    stw r14, r15, 0
    jal r0, next

    # === Interpret mode: parse and emit immediately ===
dotquote_interpret:
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0
    lui r12, %hi(var_to_in)
    addi r12, r12, %lo(var_to_in)
    ldw r4, r12, 0         # r12 = ptr to >IN, r4 = >IN value
    # >IN is already past the space after .": the interpreter consumed it
dotquote_i_loop:
    bge r4, r2, dotquote_i_end
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34        # '"'
    beq r6, r7, dotquote_i_quote
    add r3, r6, r0         # r3 = char to emit
    debug r3
    addi r4, r4, 1
    jal r0, dotquote_i_loop
dotquote_i_quote:
    addi r4, r4, 1         # skip past "
dotquote_i_end:
    stw r12, r4, 0         # update >IN (r12 = ptr to var_to_in)
    jal r0, next

# Word: ' ( "name" -- xt )
# Parse the next word and return its execution token
.text
    .align 2
head_tick:
    .word head_dotquote
    .byte 1
    .ascii "'"
    .align 2
xt_tick:
    .word docol_word
    .word xt_word
    .word xt_find          # ( xt flag ), or ( c-addr 0 ) for an undefined name
    .word xt_dup
    .word xt_0branch
    .word 8                # flag = 0: the undefined path below
    .word xt_drop
    .word xt_exit
    .word xt_undefined     # prints "name ?", then -13 THROW (ABORT when uncaught)

# Word: ['] ( "name" -- ) IMMEDIATE compile-time
# At compile time: parse next word, find its XT, compile LIT <xt>
.text
    .align 2
head_bracket_tick:
    .word head_tick
    .byte 0xA3             # length 3 + IMMEDIATE flag (0x80)  # compile-only
    .ascii "[']"
    .align 2
xt_bracket_tick:
    .word docol_word
    .word xt_word
    .word xt_find          # ( xt flag ), or ( c-addr 0 ) for an undefined name
    .word xt_dup
    .word xt_0branch
    .word 24               # an undefined name: the path after EXIT
    .word xt_drop
    .word xt_lit
    .word xt_lit           # pushes xt_lit itself as a literal
    .word xt_comma         # compile xt_lit at HERE
    .word xt_comma         # compile the XT at HERE
    .word xt_exit
    .word xt_undefined

# Word: CHAR ( "name" -- char )
# Parse the next word and push its first character (case-preserving)
.text
    .align 2
head_char:
    .word head_bracket_tick
    .byte 4
    .ascii "CHAR"
    .align 2
xt_char:
    .word docol_word
    .word xt_parse_word    # ( addr u ) - case-preserving, no uppercase
    .word xt_drop          # ( addr )
    .word xt_cfetch        # ( char )
    .word xt_exit

# Word: [CHAR] ( "name" -- ) IMMEDIATE compile-time
# At compile time: parse next word, get first char, compile LIT <char>
.text
    .align 2
head_bracket_char:
    .word head_char
    .byte 0xA6             # length 6 + IMMEDIATE flag (0x80)  # compile-only
    .ascii "[CHAR]"
    .align 2
xt_bracket_char:
    .word docol_word
    .word xt_parse_word    # ( addr u ) - case-preserving
    .word xt_drop          # ( addr )
    .word xt_cfetch        # ( char )
    .word xt_lit
    .word xt_lit           # pushes xt_lit itself
    .word xt_comma         # compile xt_lit at HERE
    .word xt_comma         # compile the char value at HERE
    .word xt_exit

# Word: RECURSE ( -- ) IMMEDIATE compile-time
# Compile a call to the word currently being defined.
# The XT : or :NONAME recorded in var_current_xt.
.text
    .align 2
head_recurse:
    .word head_bracket_char
    .byte 0xA7             # length 7 + IMMEDIATE flag (0x80)  # compile-only
    .ascii "RECURSE"
    .align 2
xt_recurse:
    .word docol_word
    .word xt_lit
    .word var_current_xt   # the XT : or :NONAME made (a :NONAME has no header to read it from)
    .word xt_fetch
    .word xt_comma         # compile XT at HERE
    .word xt_exit

# Word: POSTPONE ( "name" -- ) IMMEDIATE compile-time
# If next word is IMMEDIATE, compile its XT directly.
# If non-immediate, compile code that will compile it later: LIT <xt> ,
.text
    .align 2
head_postpone:
    .word head_recurse
    .byte 0xA8             # length 8 + IMMEDIATE flag (0x80)  # compile-only
    .ascii "POSTPONE"
    .align 2
xt_postpone:
    .word docol_word
    .word xt_word          # parse next token
    .word xt_find          # ( xt flag ): 1 immediate, -1 normal, or ( c-addr 0 )
    .word xt_dup
    .word xt_0branch
    .word 104              # an undefined name: the path after EXIT
    # S" is STATE-smart; its compilation semantics on their own are (S"), and
    # that is what POSTPONE S" must append (postpone.fs: [ postpone-S" XY" ])
    .word xt_over
    .word xt_lit
    .word xt_squote
    .word xt_equals
    .word xt_0branch
    .word 24               # not S": skip the 6 cells below
    .word xt_drop
    .word xt_drop
    .word xt_lit
    .word xt_squote_c
    .word xt_lit
    .word 1                # ( (S")-xt 1 ): compiled like an immediate word
    .word xt_zero_less     # -1 (normal) -> true; 1 (immediate) -> false
    .word xt_0branch
    .word 36               # immediate: skip 9 cells to the , below
    # non-immediate: compile LIT <xt> ,
    .word xt_lit
    .word xt_lit           # push xt_lit as literal
    .word xt_comma         # compile xt_lit at HERE
    .word xt_comma         # compile the XT at HERE
    .word xt_lit
    .word xt_comma         # push xt_comma as literal
    .word xt_comma         # compile xt_comma at HERE
    .word xt_branch
    .word 4                # skip 1 cell to EXIT
    # immediate word: just compile its XT
    .word xt_comma
    # THEN:
    .word xt_exit
    .word xt_undefined

# save_throw_name: the name in word_buf, as it was written in the source
# (word_buf has it uppercased), to throw_name as a counted string, for
# the report of -13 or -14 ((THROW-NAME)).  jal r31; clobbers r1-r6.
save_throw_name:
    lui r1, %hi(word_buf)
    addi r1, r1, %lo(word_buf)
    lui r2, %hi(throw_name)
    addi r2, r2, %lo(throw_name)
    ldbu r3, r1, 0           # the length byte, then that many characters
    stb r2, r3, 0
    lui r1, %hi(var_word_src)
    addi r1, r1, %lo(var_word_src)
    ldw r1, r1, 0
    addi r1, r1, -1          # so that character i+1 is at r1+i+1, as in word_buf
    addi r4, r0, 1
save_throw_name_loop:
    blt r3, r4, save_throw_name_done
    add r5, r1, r4
    ldbu r5, r5, 0
    add r6, r2, r4
    stb r6, r5, 0
    addi r4, r4, 1
    jal r0, save_throw_name_loop
save_throw_name_done:
    jalr r0, r31, 0

# Word: (THROW-NAME) ( -- c-addr ) the counted name the last -13 or -14
# from the interpreter, ' or POSTPONE was about; .THROW writes it, and
# empties it
.text
    .align 2
head_throw_name:
    .word head_postpone
    .byte 12
    .ascii "(THROW-NAME)"
    .align 2
xt_throw_name:
    .word throw_name_word
throw_name_word:
    lui r1, %hi(throw_name)
    addi r1, r1, %lo(throw_name)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# (UNDEFINED) ( c-addr 0 -- ) the name in word_buf is not defined: say so and
# -13 THROW -- caught by CATCH, else ABORT.  ' ['] and POSTPONE used to
# leave a 0 and go on, and IS or TO then wrote through it (address 8).
.text
    .align 2
head_undefined:
    .word head_throw_name
    .byte 11
    .ascii "(UNDEFINED)"
    .align 2
xt_undefined:
    .word undefined_word
undefined_word:
    addi r28, r28, 8         # drop the c-addr 0
    jal r31, save_throw_name # for the report, as the interpreter does
undefined_throw:
    addi r28, r28, -4
    addi r1, r0, -13         # undefined word
    stw r28, r1, 0
    jal r0, throw_word

# Word: C, ( char -- ) store byte at HERE, advance HERE by 1
.text
    .align 2
head_ccomma:
    .word head_undefined
    .byte 2
    .ascii "C,"
    .align 2
xt_ccomma:
    .word ccomma_word
ccomma_word:
    ldw r1, r28, 0         # char
    addi r28, r28, 4       # pop
    lui r2, %hi(var_here)
    addi r2, r2, %lo(var_here)
    ldw r3, r2, 0          # HERE
    addi r4, r3, 1
    lui r5, %hi(user_dictionary_end)
    addi r5, r5, %lo(user_dictionary_end)
    bltu r5, r4, ccomma_overflow
    stb r3, r1, 0          # store byte
    stw r2, r4, 0          # update HERE
    jal r0, next
ccomma_overflow:
    addi r1, r0, -8           # dictionary overflow
    jal r0, throw_r1

# Word: U< ( u1 u2 -- flag ) unsigned less-than
.text
    .align 2
head_ult:
    .word head_ccomma
    .byte 2
    .ascii "U<"
    .align 2
xt_ult:
    .word ult_word
ult_word:
    ldw r1, r28, 0         # b (TOS)
    ldw r2, r28, 4         # a (second)
    addi r3, r0, 0
    bltu r2, r1, ult_set
    jal r0, ult_push
ult_set:
    addi r3, r0, -1   # true is all ones (Forth 2012)
ult_push:
    addi r28, r28, 4
    stw r28, r3, 0
    jal r0, next

# Word: <# ( -- ) Begin pictured numeric output
.text
    .align 2
head_less_sharp:
    .word head_ult
    .byte 2
    .ascii "<#"
    .align 2
xt_less_sharp:
    .word less_sharp_word
less_sharp_word:
    lui r1, %hi(pno_buf)
    addi r1, r1, %lo(pno_buf)
    addi r1, r1, 128          # pno_buf + 128 (one past end)
    lui r2, %hi(var_hld)
    addi r2, r2, %lo(var_hld)
    stw r2, r1, 0             # HLD = pno_buf + 128
    jal r0, next

# Word: HOLD ( char -- ) Prepend char to pictured output buffer
.text
    .align 2
head_hold:
    .word head_less_sharp
    .byte 4
    .ascii "HOLD"
    .align 2
xt_hold:
    .word hold_word
hold_word:
    ldw r1, r28, 0            # char
    addi r28, r28, 4          # pop
    lui r2, %hi(var_hld)
    addi r2, r2, %lo(var_hld)
    ldw r3, r2, 0             # HLD
    addi r3, r3, -1           # --HLD
    lui r4, %hi(pno_buf)
    addi r4, r4, %lo(pno_buf)
    bltu r3, r4, hold_overflow  # walked past start of buffer
    stb r3, r1, 0             # *HLD = char
    stw r2, r3, 0             # save updated HLD
    jal r0, next
hold_overflow:
    addi r1, r0, -17           # pictured numeric output string overflow
    jal r0, throw_r1

# Word: #> ( ud -- addr len ) End pictured numeric output
.text
    .align 2
head_sharp_greater:
    .word head_hold
    .byte 2
    .ascii "#>"
    .align 2
xt_sharp_greater:
    .word sharp_greater_word
sharp_greater_word:
    lui r2, %hi(var_hld)
    addi r2, r2, %lo(var_hld)
    ldw r3, r2, 0             # HLD = start addr
    lui r4, %hi(pno_buf)
    addi r4, r4, %lo(pno_buf)
    addi r4, r4, 128          # pno_buf + 128 = end
    sub r5, r4, r3            # len = end - HLD
    addi r28, r28, 4          # pop ud_hi (double-cell input)
    stw r28, r3, 0            # replace ud_lo with addr
    addi r28, r28, -4         # push
    stw r28, r5, 0            # TOS = len
    jal r0, next

# Word: PICK ( n -- x ) Copy n-th stack item (0=DUP, 1=OVER, etc.)
.text
    .align 2
head_pick:
    .word head_sharp_greater
    .byte 4
    .ascii "PICK"
    .align 2
xt_pick:
    .word pick_word
pick_word:
    ldw r1, r28, 0        # n
    # Bounds: address = DSP + (n+1)*4 must be < dstack_top
    addi r2, r1, 1         # n+1
    add r2, r2, r2
    add r2, r2, r2         # (n+1)*4
    add r3, r28, r2        # candidate address
    lui r4, %hi(dstack_top)
    addi r4, r4, %lo(dstack_top)
    bgeu r3, r4, pick_oob  # past stack top
    ldw r2, r3, 0          # fetch item
    stw r28, r2, 0         # replace TOS
    jal r0, next
pick_oob:
    addi r1, r0, -4           # stack underflow
    jal r0, throw_r1

# Word: 2! ( x1 x2 addr -- ) Store pair: x2 at addr, x1 at addr+4
.text
    .align 2
head_two_store:
    .word head_pick
    .byte 2
    .ascii "2!"
    .align 2
xt_two_store:
    .word two_store_word
two_store_word:
    ldw r1, r28, 0        # r1 = addr
    ldw r2, r28, 4        # r2 = x2
    ldw r3, r28, 8        # r3 = x1
    stw r1, r2, 0         # *addr = x2
    stw r1, r3, 4         # *(addr+4) = x1
    addi r28, r28, 12     # pop 3 items
    jal r0, next

# Word: 2@ ( addr -- x1 x2 ) Fetch pair: x1 from addr+4, x2 from addr
.text
    .align 2
head_two_fetch:
    .word head_two_store
    .byte 2
    .ascii "2@"
    .align 2
xt_two_fetch:
    .word two_fetch_word
two_fetch_word:
    ldw r1, r28, 0        # r1 = addr
    ldw r2, r1, 4         # r2 = x1 (addr+4)
    ldw r3, r1, 0         # r3 = x2 (addr)
    stw r28, r2, 0        # replace TOS with x1
    addi r28, r28, -4
    stw r28, r3, 0        # push x2
    jal r0, next

# Word: 2>R ( x1 x2 -- ) (R: -- x1 x2)
.text
    .align 2
head_two_to_r:
    .word head_two_fetch
    .byte 3
    .ascii "2>R"
    .align 2
xt_two_to_r:
    .word two_to_r_word
two_to_r_word:
    ldw r1, r28, 4        # r1 = x1
    ldw r2, r28, 0        # r2 = x2
    addi r28, r28, 8      # pop 2 from data stack
    addi r27, r27, -4
    stw r27, r1, 0        # push x1 (deeper)
    addi r27, r27, -4
    stw r27, r2, 0        # push x2 (on top)
    jal r0, next

# Word: 2R> ( -- x1 x2 ) (R: x1 x2 --)
.text
    .align 2
head_two_r_from:
    .word head_two_to_r
    .byte 3
    .ascii "2R>"
    .align 2
xt_two_r_from:
    .word two_r_from_word
two_r_from_word:
    ldw r2, r27, 0        # r2 = x2 (top of return stack)
    ldw r1, r27, 4        # r1 = x1 (deeper)
    addi r27, r27, 8      # pop 2 from return stack
    addi r28, r28, -4
    stw r28, r1, 0        # push x1
    addi r28, r28, -4
    stw r28, r2, 0        # push x2
    jal r0, next

# Word: 2R@ ( -- x1 x2 ) (R: x1 x2 -- x1 x2)
.text
    .align 2
head_two_r_fetch:
    .word head_two_r_from
    .byte 3
    .ascii "2R@"
    .align 2
xt_two_r_fetch:
    .word two_r_fetch_word
two_r_fetch_word:
    ldw r2, r27, 0        # r2 = x2
    ldw r1, r27, 4        # r1 = x1
    addi r28, r28, -4
    stw r28, r1, 0        # push x1
    addi r28, r28, -4
    stw r28, r2, 0        # push x2
    jal r0, next

# Word: S>D ( n -- d ) Sign-extend single to double
.text
    .align 2
head_s_to_d:
    .word head_two_r_fetch
    .byte 3
    .ascii "S>D"
    .align 2
xt_s_to_d:
    .word s_to_d_word
s_to_d_word:
    ldw r1, r28, 0        # n
    slt r2, r1, r0        # 1 if n<0, else 0
    sub r2, r0, r2        # 0 or -1 (sign extension)
    addi r28, r28, -4
    stw r28, r2, 0        # push hi
    jal r0, next

# Word: D+ ( d1 d2 -- d3 ) Add doubles with carry
.text
    .align 2
head_d_plus:
    .word head_s_to_d
    .byte 2
    .ascii "D+"
    .align 2
xt_d_plus:
    .word d_plus_word
d_plus_word:
    ldw r4, r28, 0        # hi2
    ldw r3, r28, 4        # lo2
    ldw r2, r28, 8        # hi1
    ldw r1, r28, 12       # lo1
    add r5, r1, r3        # lo3 = lo1 + lo2
    sltu r6, r5, r1       # carry
    add r7, r2, r4        # hi1 + hi2
    add r7, r7, r6        # hi3 = hi1 + hi2 + carry
    addi r28, r28, 8      # pop 2 (4->2)
    stw r28, r7, 0        # hi3
    stw r28, r5, 4        # lo3
    jal r0, next

# Word: D- ( d1 d2 -- d3 ) Subtract doubles with borrow
.text
    .align 2
head_d_minus:
    .word head_d_plus
    .byte 2
    .ascii "D-"
    .align 2
xt_d_minus:
    .word d_minus_word
d_minus_word:
    ldw r4, r28, 0        # hi2
    ldw r3, r28, 4        # lo2
    ldw r2, r28, 8        # hi1
    ldw r1, r28, 12       # lo1
    sltu r6, r1, r3       # borrow = (lo1 < lo2)
    sub r5, r1, r3        # lo3 = lo1 - lo2
    sub r7, r2, r4        # hi1 - hi2
    sub r7, r7, r6        # hi3 = hi1 - hi2 - borrow
    addi r28, r28, 8
    stw r28, r7, 0
    stw r28, r5, 4
    jal r0, next

# Word: UM/MOD ( ud u -- rem quot ) Unsigned 64/32 division
.text
    .align 2
head_um_mod:
    .word head_d_minus
    .byte 6
    .ascii "UM/MOD"
    .align 2
xt_um_mod:
    .word um_mod_word
um_mod_word:
    ldw r3, r28, 0        # u (divisor)
    ldw r2, r28, 4        # ud_hi -> remainder
    ldw r1, r28, 8        # ud_lo -> quotient
    beq r3, r0, div_zero  # -10
    bgeu r2, r3, div_range  # the quotient needs more than 32 bits: -11
    addi r4, r0, 32       # counter
    addi r6, r0, 31       # shift constant
um_mod_loop:
    srl r5, r1, r6        # carry = bit 31 of quotient
    srl r8, r2, r6        # bit 31 of remainder: the shift below would lose it
    add r1, r1, r1        # quotient <<= 1
    add r2, r2, r2        # remainder <<= 1
    add r2, r2, r5        # remainder += carry
    bne r8, r0, um_mod_sub  # 33-bit remainder is >= any divisor (MAX-UINT MAX-UINT UM* MAX-UINT UM/MOD)
    sltu r7, r2, r3       # r7 = (remainder < divisor)
    bne r7, r0, um_mod_skip
um_mod_sub:
    sub r2, r2, r3        # remainder -= divisor
    addi r1, r1, 1        # set quotient bit
um_mod_skip:
    addi r4, r4, -1
    bne r4, r0, um_mod_loop
    addi r28, r28, 4      # pop 1 (3->2)
    stw r28, r1, 0        # quotient
    stw r28, r2, 4        # remainder
    jal r0, next

# Word: UM* ( u1 u2 -- ud ) Unsigned 32x32->64 multiply
.text
    .align 2
head_um_star:
    .word head_um_mod
    .byte 3
    .ascii "UM*"
    .align 2
xt_um_star:
    .word um_star_word
um_star_word:
    ldw r2, r28, 0        # u2
    ldw r1, r28, 4        # u1
    mul r3, r1, r2         # lo = low 32 bits
    mulhu r4, r1, r2       # hi = unsigned high
    stw r28, r4, 0         # hi (TOS)
    stw r28, r3, 4         # lo (NOS)
    jal r0, next

# Word: M* ( n1 n2 -- d ) Signed 32x32->64 multiply
.text
    .align 2
head_m_star:
    .word head_um_star
    .byte 2
    .ascii "M*"
    .align 2
xt_m_star:
    .word m_star_word
m_star_word:
    ldw r2, r28, 0        # n2
    ldw r1, r28, 4        # n1
    mul r3, r1, r2         # lo (same bits signed or unsigned)
    mulh r4, r1, r2        # hi (signed — MULH is signed on SLOW-32)
    stw r28, r4, 0         # hi
    stw r28, r3, 4         # lo
    jal r0, next

# Word: EVALUATE ( addr u -- ) Interpret a string
# Saves/restores >IN, SOURCE-PTR, #TIB, interp_saved_ip, interp_resume_target
.text
    .align 2
head_evaluate:
    .word head_m_star
    .byte 8
    .ascii "EVALUATE"
    .align 2
xt_evaluate:
    .word evaluate_word
evaluate_word:
    addi r1, r0, -1            # a string: SOURCE-ID is -1, BLK 0 (6.1.1360, 7.6.1.1360)
    addi r28, r28, -8
    stw r28, r1, 4
    stw r28, r0, 0
paren_evaluate_word:           # (EVALUATE) ( c-addr u id blk -- ): a line of a file, a block
    ldw r9, r28, 0
    addi r28, r28, 4
    lui r1, %hi(var_blk)
    addi r1, r1, %lo(var_blk)
    ldw r2, r1, 0
    stw r1, r9, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push BLK
    ldw r9, r28, 0
    addi r28, r28, 4
    lui r1, %hi(var_source_id)
    addi r1, r1, %lo(var_source_id)
    ldw r2, r1, 0
    stw r1, r9, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push SOURCE-ID

    # Save interpreter state on return stack
    lui r1, %hi(interp_saved_ip)
    addi r1, r1, %lo(interp_saved_ip)
    ldw r2, r1, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push interp_saved_ip

    lui r1, %hi(interp_resume_target)
    addi r1, r1, %lo(interp_resume_target)
    ldw r2, r1, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push interp_resume_target

    lui r1, %hi(var_to_in)
    addi r1, r1, %lo(var_to_in)
    ldw r2, r1, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push >IN

    lui r1, %hi(var_source_len)
    addi r1, r1, %lo(var_source_len)
    ldw r2, r1, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push #TIB

    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r2, r1, 0
    addi r27, r27, -4
    stw r27, r2, 0             # push SOURCE-PTR

    # Pop ( addr u ) from data stack
    ldw r9, r28, 0             # u = length
    ldw r8, r28, 4             # addr = source
    addi r28, r28, 8

    # Set #TIB = u
    lui r1, %hi(var_source_len)
    addi r1, r1, %lo(var_source_len)
    stw r1, r9, 0

    # Set SOURCE-PTR = addr
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    stw r1, r8, 0

    # Set >IN = 0
    lui r1, %hi(var_to_in)
    addi r1, r1, %lo(var_to_in)
    stw r1, r0, 0

    # Call INTERPRET (threaded)
    # Save current IP, set up mini-thread
    addi r27, r27, -4
    stw r27, r26, 0            # push IP to return stack

    lui r26, %hi(evaluate_thread)
    addi r26, r26, %lo(evaluate_thread)
    jal r0, next

.text
evaluate_thread:
    .word xt_interpret
    .word xt_evaluate_resume

    .align 2
xt_evaluate_resume:
    .word evaluate_resume
evaluate_resume:
    # Restore IP
    ldw r26, r27, 0
    addi r27, r27, 4

    # Restore SOURCE-PTR
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    stw r1, r2, 0

    # Restore #TIB
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(var_source_len)
    addi r1, r1, %lo(var_source_len)
    stw r1, r2, 0

    # Restore >IN
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(var_to_in)
    addi r1, r1, %lo(var_to_in)
    stw r1, r2, 0

    # Restore interp_resume_target
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(interp_resume_target)
    addi r1, r1, %lo(interp_resume_target)
    stw r1, r2, 0

    # Restore interp_saved_ip
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(interp_saved_ip)
    addi r1, r1, %lo(interp_saved_ip)
    stw r1, r2, 0

    # Restore SOURCE-ID
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(var_source_id)
    addi r1, r1, %lo(var_source_id)
    stw r1, r2, 0

    # Restore BLK
    ldw r2, r27, 0
    addi r27, r27, 4
    lui r1, %hi(var_blk)
    addi r1, r1, %lo(var_blk)
    stw r1, r2, 0

    jal r0, next

# Word: ABORT ( -- ) Reset stacks and state, jump to REPL
.text
    .align 2
head_abort:
    .word head_evaluate
    .byte 5
    .ascii "ABORT"
    .align 2
xt_abort:
    .word abort_word
abort_word:
    addi r1, r0, -1            # ABORT is -1 THROW (9.6.2.0670)
    jal r0, throw_r1

# abort_reset: what an uncaught THROW comes to, its code in r1 (kept in
# THROW-CODE for QUIT-HOOK): the stacks emptied, interpretation state,
# and the user input device the input source.  The search order and the
# compilation word list stay as they were, as QUIT leaves them (6.1.2050)
# and gforth does: the lines after an error find what they did before
abort_reset:
    lui r2, %hi(var_throw_code)
    addi r2, r2, %lo(var_throw_code)
    stw r2, r1, 0
    lui r28, %hi(dstack_top)
    addi r28, r28, %lo(dstack_top)
    lui r27, %hi(rstack_top)
    addi r27, r27, %lo(rstack_top)
    lui r1, %hi(var_state)
    addi r1, r1, %lo(var_state)
    stw r1, r0, 0              # STATE = 0
    lui r1, %hi(var_catch_frame)
    addi r1, r1, %lo(var_catch_frame)
    stw r1, r0, 0              # var_catch_frame = 0
    lui r1, %hi(var_cf_sp)
    addi r1, r1, %lo(var_cf_sp)
    stw r1, r0, 0              # control-flow validation depth = 0
    jal r0, quit_source

# quit_source: the user input device becomes the input source again, and
# the line is read after QUIT-HOOK has run (it closes the files being
# included and says where an uncaught error happened)
quit_source:
    lui r1, %hi(var_source_id)
    addi r1, r1, %lo(var_source_id)
    stw r1, r0, 0
    lui r1, %hi(var_blk)
    addi r1, r1, %lo(var_blk)
    stw r1, r0, 0
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    lui r2, %hi(tib)
    addi r2, r2, %lo(tib)
    stw r1, r2, 0
    lui r1, %hi(var_source_len)
    addi r1, r1, %lo(var_source_len)
    stw r1, r0, 0
    lui r1, %hi(var_to_in)
    addi r1, r1, %lo(var_to_in)
    stw r1, r0, 0
    lui r1, %hi(interp_resume_target)
    addi r1, r1, %lo(interp_resume_target)
    lui r2, %hi(interpret_loop)
    addi r2, r2, %lo(interpret_loop)
    stw r1, r2, 0
    lui r26, %hi(quit_entry)
    addi r26, r26, %lo(quit_entry)
    jal r0, next

# Word: (?DO) runtime ( limit start -- ) Conditional loop entry
# If limit == start, skip loop body (branch forward using offset).
# Otherwise push limit/start to return stack and skip the offset cell.
.text
    .align 2
head_qdo_runtime:
    .word head_abort
    .byte 5
    .ascii "(?DO)"
    .align 2
xt_qdo_runtime:
    .word qdo_runtime_word
qdo_runtime_word:
    ldw r1, r28, 4             # r1 = limit (NOS)
    ldw r2, r28, 0             # r2 = start (TOS)
    addi r28, r28, 8           # pop both
    beq r1, r2, qdo_skip
    # Enter loop: push to return stack
    addi r27, r27, -4
    stw r27, r1, 0             # push limit
    addi r27, r27, -4
    stw r27, r2, 0             # push index
    addi r26, r26, 4           # skip offset cell
    jal r0, next
qdo_skip:
    # Skip loop body: branch forward
    ldw r1, r26, 0             # load forward offset
    addi r26, r26, 4           # skip offset cell
    add r26, r26, r1           # IP += offset
    jal r0, next

# Word: ?DO ( limit start -- ) IMMEDIATE - Conditional DO loop
# Like DO but skips loop body if limit == start.
.text
    .align 2
head_qdo_compile:
    .word head_qdo_runtime
    .byte 0xA3                 # IMMEDIATE, length 3  # compile-only
    .ascii "?DO"
    .align 2
xt_qdo_compile:
    .word qdo_compile_word
qdo_compile_word:

    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0              # r2 = HERE

    # Compile xt_qdo_runtime at HERE
    lui r3, %hi(xt_qdo_runtime)
    addi r3, r3, %lo(xt_qdo_runtime)
    stw r2, r3, 0              # [HERE] = xt_qdo_runtime
    addi r2, r2, 4

    # Save current leave-list head, reset for this loop
    lui r4, %hi(var_leave_list)
    addi r4, r4, %lo(var_leave_list)
    ldw r5, r4, 0              # r5 = old leave-list head
    stw r4, r0, 0              # var_leave_list = 0 (empty for new loop)

    # Compile offset placeholder at HERE (will be patched by LOOP/+LOOP)
    # Chain this placeholder into the leave-list so LOOP patches it
    addi r6, r2, 0             # r6 = address of placeholder cell
    stw r6, r0, 0              # [placeholder] = 0 (no prior LEAVE)
    stw r4, r6, 0              # var_leave_list = placeholder addr
    addi r2, r2, 4

    # Update HERE
    stw r1, r2, 0

    # Push old leave-list head and HERE (loop-back target) on data stack
    addi r28, r28, -4
    stw r28, r5, 0             # push old leave-list head
    addi r28, r28, -4
    stw r28, r2, 0             # push HERE (loop-back target for LOOP)
    addi r3, r0, 3             # DO-SYS, for LOOP / +LOOP to find
    jal r31, cf_push
qdo_compile_done:
    jal r0, next

# Word: PARSE ( char -- addr u ) Parse from >IN until delimiter
# Does NOT skip leading delimiters. Updates >IN past delimiter.
.text
    .align 2
head_parse:
    .word head_qdo_compile
    .byte 5
    .ascii "PARSE"
    .align 2
xt_parse:
    .word parse_impl_word
parse_impl_word:
    ldw r8, r28, 0             # r8 = delimiter char
    addi r28, r28, 4           # pop delimiter

    # Load SOURCE base
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0

    # Load #TIB
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0              # r2 = #TIB

    # Load >IN
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0              # r4 = >IN

    # r9 = start address (TIB + >IN)
    add r9, r1, r4
    # r10 = count
    add r10, r0, r0            # count = 0

parse_impl_scan:
    # Check if >IN + count >= #TIB
    add r5, r4, r10
    bge r5, r2, parse_impl_end_nodel
    # Load char at TIB[>IN + count]
    add r6, r1, r5
    ldbu r7, r6, 0
    beq r7, r8, parse_impl_end_found
    addi r10, r10, 1
    jal r0, parse_impl_scan

parse_impl_end_found:
    # Delimiter found: >IN = start_offset + count + 1 (skip delimiter)
    add r5, r4, r10
    addi r5, r5, 1
    stw r3, r5, 0              # update >IN
    jal r0, parse_impl_push

parse_impl_end_nodel:
    # End of input, no delimiter: >IN = start_offset + count
    add r5, r4, r10
    stw r3, r5, 0              # update >IN

parse_impl_push:
    # Push (addr count) on data stack
    addi r28, r28, -4
    stw r28, r9, 0             # push start address
    addi r28, r28, -4
    stw r28, r10, 0            # push count
    jal r0, next

# Word: 2/ ( n -- n/2 ) Arithmetic right shift by 1
.text
    .align 2
head_two_div:
    .word head_parse
    .byte 2
    .ascii "2/"
    .align 2
xt_two_div:
    .word two_div_word
two_div_word:
    ldw r1, r28, 0
    srai r1, r1, 1             # arithmetic right shift preserves sign
    stw r28, r1, 0
    jal r0, next

# Word: SOURCE-ID ( -- 0 | -1 | fileid ) the input source: 0 the user input
# device, -1 a string (EVALUATE), else the file being included
.text
    .align 2
head_source_id:
    .word head_two_div
    .byte 9
    .ascii "SOURCE-ID"
    .align 2
xt_source_id:
    .word source_id_word
source_id_word:
    lui r1, %hi(var_source_id)
    addi r1, r1, %lo(var_source_id)
    ldw r1, r1, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: MS ( n -- ) Sleep for n milliseconds
.text
    .align 2
head_ms:
    .word head_source_id
    .byte 2
    .ascii "MS"
    .align 2
xt_ms:
    .word ms_word
ms_word:
    ldw r3, r28, 0     # n (ms) — first C arg goes in r3
    addi r28, r28, 4   # pop
    # usleep takes microseconds. n ms = n * 1000 us.
    addi r1, r0, 1000
    mul r3, r3, r1
    jal usleep
    jal r0, next

# Word: QUIT ( -- ) Reset return stack and enter interpretation loop
.text
    .align 2
head_quit:
    .word head_ms
    .byte 4
    .ascii "QUIT"
    .align 2
xt_quit:
    .word quit_word
quit_word:
    lui r1, %hi(var_throw_code)
    addi r1, r1, %lo(var_throw_code)
    stw r1, r0, 0              # no error: QUIT-HOOK only closes the files
    # Reset return stack
    lui r27, %hi(rstack_top)
    addi r27, r27, %lo(rstack_top)
    lui r1, %hi(var_catch_frame)
    addi r1, r1, %lo(var_catch_frame)
    stw r1, r0, 0              # the frames were on it
    # Reset state to 0 (interpreting)
    lui r1, %hi(var_state)
    addi r1, r1, %lo(var_state)
    stw r1, r0, 0
    jal r0, quit_source

# Word: LIMIT ( -- a-addr )
.text
    .align 2
head_limit:
    .word head_quit
    .byte 5
    .ascii "LIMIT"
    .align 2
xt_limit:
    .word limit_word
limit_word:
    lui r1, %hi(user_dictionary_end)
    addi r1, r1, %lo(user_dictionary_end)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: BIN ( fam1 -- fam2 ) Standard: no-op for us as flags are already binary
.text
    .align 2
head_bin:
    .word head_limit
    .byte 3
    .ascii "BIN"
    .align 2
xt_bin:
    .word bin_word
bin_word:
    jal r0, next

# Word: OPEN-FILE ( c-addr u fam -- fileid ior )
.text
    .align 2
head_open_file:
    .word head_bin
    .byte 9
    .ascii "OPEN-FILE"
    .align 2
xt_open_file:
    .word open_file_word
open_file_word:
    ldw r6, r28, 0     # r6 = fam (flags)
    ldw r4, r28, 4     # r4 = u (len)
    ldw r5, r28, 8     # r5 = c-addr (path)
    addi r28, r28, 12  # pop 3

    addi r7, r0, 512
    bgeu r4, r7, open_file_err

    lui r8, %hi(file_path_buf)
    addi r8, r8, %lo(file_path_buf)
    add r9, r0, r0
open_file_copy:
    bgeu r9, r4, open_file_done
    add r10, r5, r9
    ldbu r11, r10, 0
    add r10, r8, r9
    stb r10, r11, 0
    addi r9, r9, 1
    jal r0, open_file_copy
open_file_done:
    add r10, r8, r4
    stb r10, r0, 0

    add r3, r8, r0     # pathname
    add r4, r6, r0     # flags
    jal open

    add r2, r0, r0     # ior = 0
    blt r1, r0, open_file_fail
    jal r0, open_file_push
open_file_fail:
    addi r2, r0, -69          # ior: the code Table 9.1 gives the word
    add r1, r0, r0     # fileid = 0 on error
    jal r0, open_file_push
open_file_err:
    add r1, r0, r0
    addi r2, r0, -69          # ior: the code Table 9.1 gives the word
open_file_push:
    addi r28, r28, -4
    stw r28, r1, 0     # fileid
    addi r28, r28, -4
    stw r28, r2, 0     # ior
    jal r0, next

# Word: READ-FILE ( c-addr u fileid -- u2 ior )
.text
    .align 2
head_read_file:
    .word head_open_file
    .byte 9
    .ascii "READ-FILE"
    .align 2
xt_read_file:
    .word read_file_word
read_file_word:
    ldw r3, r28, 0     # r3 = fileid
    ldw r5, r28, 4     # r5 = u (len)
    ldw r4, r28, 8     # r4 = c-addr (buf)
    addi r28, r28, 12  # pop 3

    jal read

    add r2, r0, r0     # ior = 0
    blt r1, r0, read_file_fail
    add r3, r1, r0     # u2
    jal r0, read_file_push
read_file_fail:
    add r3, r0, r0
    addi r2, r0, -70          # ior: the code Table 9.1 gives the word
read_file_push:
    addi r28, r28, -4
    stw r28, r3, 0     # u2
    addi r28, r28, -4
    stw r28, r2, 0     # ior
    jal r0, next

# Word: WRITE-FILE ( c-addr u fileid -- ior )
.text
    .align 2
head_write_file:
    .word head_read_file
    .byte 10
    .ascii "WRITE-FILE"
    .align 2
xt_write_file:
    .word write_file_word
write_file_word:
    ldw r3, r28, 0     # r3 = fileid
    ldw r5, r28, 4     # r5 = u (len)
    ldw r4, r28, 8     # r4 = c-addr (buf)
    addi r28, r28, 12  # pop 3

    add r14, r5, r0    # save len in callee-saved r14
    jal write

    add r2, r0, r0     # ior = 0
    blt r1, r0, write_file_fail
    bne r1, r14, write_file_fail
    jal r0, write_file_push
write_file_fail:
    addi r2, r0, -75          # ior: the code Table 9.1 gives the word
write_file_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: CLOSE-FILE ( fileid -- ior )
.text
    .align 2
head_close_file:
    .word head_write_file
    .byte 10
    .ascii "CLOSE-FILE"
    .align 2
xt_close_file:
    .word close_file_word
close_file_word:
    ldw r3, r28, 0
    addi r28, r28, 4
    jal close

    add r2, r0, r0
    blt r1, r0, close_file_fail
    jal r0, close_file_push
close_file_fail:
    addi r2, r0, -62          # ior: the code Table 9.1 gives the word
close_file_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: FILE-SIZE ( fileid -- ud ior )
.text
    .align 2
head_file_size:
    .word head_close_file
    .byte 9
    .ascii "FILE-SIZE"
    .align 2
xt_file_size:
    .word file_size_word
file_size_word:
    ldw r3, r28, 0     # r3 = fileid
    addi r28, r28, 4

    lui r4, %hi(file_stat_buf)
    addi r4, r4, %lo(file_stat_buf)
    jal fstat

    add r2, r0, r0     # ior = 0
    bne r1, r0, file_size_fail
    lui r4, %hi(file_stat_buf)    # reload r4 (clobbered by fstat call)
    addi r4, r4, %lo(file_stat_buf)
    ldw r3, r4, 40     # st_size lo
    ldw r4, r4, 44     # st_size hi
    jal r0, file_size_push
file_size_fail:
    add r3, r0, r0
    add r4, r0, r0
    addi r2, r0, -66          # ior: the code Table 9.1 gives the word
file_size_push:
    addi r28, r28, -4
    stw r28, r3, 0     # lo
    addi r28, r28, -4
    stw r28, r4, 0     # hi
    addi r28, r28, -4
    stw r28, r2, 0     # ior
    jal r0, next

# Word: REPOSITION-FILE ( ud fileid -- ior )
.text
    .align 2
head_reposition_file:
    .word head_file_size
    .byte 15
    .ascii "REPOSITION-FILE"
    .align 2
xt_reposition_file:
    .word reposition_file_word
reposition_file_word:
    ldw r3, r28, 0     # fileid
    ldw r6, r28, 4     # hi
    ldw r4, r28, 8     # lo
    addi r28, r28, 12

    bne r6, r0, reposition_file_fail
    add r5, r0, r0     # SEEK_SET = 0
    jal lseek

    add r2, r0, r0
    blt r1, r0, reposition_file_fail
    jal r0, reposition_file_push
reposition_file_fail:
    addi r2, r0, -73          # ior: the code Table 9.1 gives the word
reposition_file_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: FILE-POSITION ( fileid -- ud ior )
.text
    .align 2
head_file_position:
    .word head_reposition_file
    .byte 13
    .ascii "FILE-POSITION"
    .align 2
xt_file_position:
    .word file_position_word
file_position_word:
    ldw r3, r28, 0
    addi r28, r28, 4

    add r4, r0, r0     # offset = 0
    addi r5, r0, 1     # SEEK_CUR
    jal lseek

    add r2, r0, r0
    blt r1, r0, file_position_fail
    add r3, r1, r0     # lo
    add r4, r0, r0     # hi
    jal r0, file_position_push
file_position_fail:
    add r3, r0, r0
    add r4, r0, r0
    addi r2, r0, -65          # ior: the code Table 9.1 gives the word
file_position_push:
    addi r28, r28, -4
    stw r28, r3, 0
    addi r28, r28, -4
    stw r28, r4, 0
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: DELETE-FILE ( c-addr u -- ior )
.text
    .align 2
head_delete_file:
    .word head_file_position
    .byte 11
    .ascii "DELETE-FILE"
    .align 2
xt_delete_file:
    .word delete_file_word
delete_file_word:
    ldw r4, r28, 0     # u (len)
    ldw r5, r28, 4     # c-addr
    addi r28, r28, 8

    addi r7, r0, 512
    bgeu r4, r7, delete_file_err

    lui r8, %hi(file_path_buf)
    addi r8, r8, %lo(file_path_buf)
    add r9, r0, r0
delete_file_copy:
    bgeu r9, r4, delete_file_done
    add r10, r5, r9
    ldbu r11, r10, 0
    add r10, r8, r9
    stb r10, r11, 0
    addi r9, r9, 1
    jal r0, delete_file_copy
delete_file_done:
    add r10, r8, r4
    stb r10, r0, 0

    add r3, r8, r0
    jal unlink

    add r2, r0, r0
    blt r1, r0, delete_file_fail
    jal r0, delete_file_push
delete_file_fail:
    addi r2, r0, -64          # ior: the code Table 9.1 gives the word
    jal r0, delete_file_push
delete_file_err:
    addi r2, r0, -64          # ior: the code Table 9.1 gives the word
delete_file_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: RENAME-FILE ( c-addr1 u1 c-addr2 u2 -- ior )
.text
    .align 2
head_rename_file:
    .word head_delete_file
    .byte 11
    .ascii "RENAME-FILE"
    .align 2
xt_rename_file:
    .word rename_file_word
rename_file_word:
    ldw r7, r28, 0     # u2
    ldw r6, r28, 4     # c-addr2
    ldw r5, r28, 8     # u1
    ldw r4, r28, 12    # c-addr1
    addi r28, r28, 16

    addi r9, r0, 512
    bgeu r5, r9, rename_file_err
    bgeu r7, r9, rename_file_err

    lui r8, %hi(file_path_buf)
    addi r8, r8, %lo(file_path_buf)
    lui r10, %hi(file_path_buf2)
    addi r10, r10, %lo(file_path_buf2)

    add r11, r0, r0
rename_file_copy1:
    bgeu r11, r5, rename_file_done1
    add r12, r4, r11
    ldbu r13, r12, 0
    add r12, r8, r11
    stb r12, r13, 0
    addi r11, r11, 1
    jal r0, rename_file_copy1
rename_file_done1:
    add r12, r8, r5
    stb r12, r0, 0

    add r11, r0, r0
rename_file_copy2:
    bgeu r11, r7, rename_file_done2
    add r12, r6, r11
    ldbu r13, r12, 0
    add r12, r10, r11
    stb r12, r13, 0
    addi r11, r11, 1
    jal r0, rename_file_copy2
rename_file_done2:
    add r12, r10, r7
    stb r12, r0, 0

    add r3, r8, r0
    add r4, r10, r0
    jal rename

    add r2, r0, r0
    blt r1, r0, rename_file_fail
    jal r0, rename_file_push
rename_file_fail:
    addi r2, r0, -72          # ior: the code Table 9.1 gives the word
    jal r0, rename_file_push
rename_file_err:
    addi r2, r0, -72          # ior: the code Table 9.1 gives the word
rename_file_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: :NONAME ( -- xt ) Start anonymous colon definition
.text
    .align 2
head_noname:
    .word head_rename_file
    .byte 7
    .ascii ":NONAME"
    .align 2
xt_noname:
    .word noname_word
noname_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0              # r2 = HERE = the XT we'll return
    addi r28, r28, -4
    stw r28, r2, 0             # push XT onto data stack
    lui r3, %hi(docol_word)
    addi r3, r3, %lo(docol_word)
    stw r2, r3, 0              # [HERE] = docol_word (codeword)
    addi r2, r2, 4
    stw r1, r2, 0              # HERE += 4
    addi r2, r2, -4
    lui r4, %hi(var_current_xt)
    addi r4, r4, %lo(var_current_xt)
    stw r4, r2, 0              # the XT RECURSE compiles: it has no header to find it by
    lui r4, %hi(var_state)
    addi r4, r4, %lo(var_state)
    addi r5, r0, 1
    stw r4, r5, 0              # STATE = 1 (compile mode)
    lui r4, %hi(var_noname_last)
    addi r4, r4, %lo(var_noname_last)
    stw r4, r5, 0              # the newest definition has no name
    jal r0, next

# Word: C" ( "string" -- ) IMMEDIATE - compile counted string literal
# Runtime: pushes c-addr where byte[0]=count, byte[1..n]=chars
.text
    .align 2
xt_cliteral:
    .word cliteral_word
cliteral_word:
    add r1, r26, r0            # r1 = c-addr (points to count byte in thread)
    ldbu r2, r26, 0            # r2 = count
    addi r2, r2, 1             # +1 for count byte itself
    addi r2, r2, 3             # round up
    addi r3, r0, -4
    and r2, r2, r3             # padded total size
    add r26, r26, r2           # advance IP past inline data
    addi r28, r28, -4
    stw r28, r1, 0             # push c-addr
    jal r0, next

.text
    .align 2
head_cquote:
    .word head_noname
    .byte 0xA2                 # IMMEDIATE flag (0x80) + length 2  # compile-only
    .ascii "C\""
    .align 2
xt_cquote:
    .word cquote_word
cquote_word:
    # Only works in compile mode
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r8, r8, 0
    beq r8, r0, cquote_done

    # Compile xt_cliteral at HERE
    lui r14, %hi(var_here)
    addi r14, r14, %lo(var_here)
    ldw r15, r14, 0            # r15 = HERE
    lui r1, %hi(xt_cliteral)
    addi r1, r1, %lo(xt_cliteral)
    stw r15, r1, 0             # compile xt_cliteral
    addi r15, r15, 4           # advance past xt
    add r16, r15, r0           # r16 = address of count byte (fill later)
    addi r15, r15, 1           # skip past count byte, chars start here

    # Parse from SOURCE: skip one leading space, then copy chars until "
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0              # r2 = #TIB
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0              # r4 = >IN

    # >IN is already past the space after the word: the interpreter consumed it

cquote_parse_loop:
    bge r4, r2, cquote_end_parse
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34            # '"'
    beq r6, r7, cquote_found_quote
    # Copy char to HERE
    stb r15, r6, 0
    addi r15, r15, 1
    addi r4, r4, 1
    jal r0, cquote_parse_loop

cquote_found_quote:
    addi r4, r4, 1             # skip past closing "

cquote_end_parse:
    # Update >IN
    stw r3, r4, 0

    # Calculate string length and store count byte
    sub r1, r15, r16
    addi r1, r1, -1            # r1 = char count (exclude count byte itself)
    addi r2, r0, 255
    bge r2, r1, cquote_fits
    addi r1, r0, -18           # more than a count byte holds: parsed string
    jal r0, throw_r1           # overflow, HERE where it was
cquote_fits:
    stb r16, r1, 0             # store count byte

    # Pad to 4-byte alignment (count byte + chars)
    # Total inline size = 1 + r1, round up to multiple of 4
    addi r2, r15, 3
    addi r5, r0, -4
    and r15, r2, r5            # r15 = aligned HERE

    # Update HERE
    stw r14, r15, 0

cquote_done:
    jal r0, next

# Word: S\" ( "string" -- ) IMMEDIATE - compile string with escape sequences
# Uses xt_sliteral runtime (same as S"), but parses backslash escapes
.text
    .align 2
head_squote_escape:
    .word head_cquote
    .byte 0x83                 # IMMEDIATE flag (0x80) + length 3
    .ascii "S\\\""             # S\"
    .align 2
xt_squote_escape:
    .word squote_escape_word
squote_escape_word:
    lui r8, %hi(var_state)
    addi r8, r8, %lo(var_state)
    ldw r8, r8, 0
    beq r8, r0, se_interpret

    # === Compile mode (r12=0) ===
    add r12, r0, r0            # r12 = 0 = compile mode flag

    # Compile xt_sliteral at HERE
    lui r14, %hi(var_here)
    addi r14, r14, %lo(var_here)
    ldw r15, r14, 0            # r15 = HERE
    lui r1, %hi(xt_sliteral)
    addi r1, r1, %lo(xt_sliteral)
    stw r15, r1, 0             # compile xt_sliteral
    addi r15, r15, 4           # advance past xt
    add r16, r15, r0           # r16 = address of length cell (fill later)
    addi r15, r15, 4           # skip length cell, chars start here
    jal r0, se_load_source

    # === Interpret mode (r12=1) ===
se_interpret:
    addi r12, r0, 1            # r12 = 1 = interpret mode flag
    # Select transient buffer (alternating)
    lui r14, %hi(squote_iwhich)
    addi r14, r14, %lo(squote_iwhich)
    ldw r8, r14, 0
    addi r9, r8, 1
    addi r10, r0, 3
    and r9, r9, r10        # a ring of four (3.3.3.4 asks for two; string.fs holds three at once)
    stw r14, r9, 0
    lui r15, %hi(squote_ibuf0)
    addi r15, r15, %lo(squote_ibuf0)
    addi r10, r0, 256
    mul r10, r8, r10
    add r15, r15, r10      # buffer r8 of the four contiguous ones
    add r16, r15, r0           # r16 = buffer start

se_load_source:
    # Parse from SOURCE: skip one leading space, then copy chars with escape processing
    lui r1, %hi(var_source_ptr)
    addi r1, r1, %lo(var_source_ptr)
    ldw r1, r1, 0
    lui r2, %hi(var_source_len)
    addi r2, r2, %lo(var_source_len)
    ldw r2, r2, 0              # r2 = #TIB
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0              # r4 = >IN

    # >IN is already past the space after the word: the interpreter consumed it

se_parse_loop:
    bge r4, r2, se_end_parse
    beq r12, r0, se_room       # compiling: into data space, unchecked (forth ISSUES)
    addi r7, r16, 255          # interpreting: a 256-byte buffer; \m writes two
    bltu r15, r7, se_room
    addi r1, r0, -18           # parsed string overflow
    jal r0, throw_r1
se_room:
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 34            # '"'
    beq r6, r7, se_found_quote
    addi r7, r0, 92            # '\'
    beq r6, r7, se_escape
    # Normal char: copy to HERE
    stb r15, r6, 0
    addi r15, r15, 1
    addi r4, r4, 1
    jal r0, se_parse_loop

se_escape:
    # Backslash found, read next char
    addi r4, r4, 1             # skip the backslash
    bge r4, r2, se_end_parse   # end of input after backslash
    add r5, r1, r4
    ldbu r6, r5, 0             # r6 = char after backslash
    addi r4, r4, 1             # consume it

    # Check each escape character
    addi r7, r0, 97            # 'a' -> BEL (7)
    beq r6, r7, se_esc_a
    addi r7, r0, 98            # 'b' -> BS (8)
    beq r6, r7, se_esc_b
    addi r7, r0, 101           # 'e' -> ESC (27)
    beq r6, r7, se_esc_e
    addi r7, r0, 102           # 'f' -> FF (12)
    beq r6, r7, se_esc_f
    addi r7, r0, 108           # 'l' -> LF (10)
    beq r6, r7, se_esc_n
    addi r7, r0, 110           # 'n' -> LF (10)
    beq r6, r7, se_esc_n
    addi r7, r0, 114           # 'r' -> CR (13)
    beq r6, r7, se_esc_r
    addi r7, r0, 116           # 't' -> TAB (9)
    beq r6, r7, se_esc_t
    addi r7, r0, 118           # 'v' -> VT (11)
    beq r6, r7, se_esc_v
    addi r7, r0, 122           # 'z' -> NUL (0)
    beq r6, r7, se_esc_z
    addi r7, r0, 92            # '\\' -> backslash (92)
    beq r6, r7, se_esc_lit
    addi r7, r0, 34            # '"' -> double quote (34)
    beq r6, r7, se_esc_lit
    addi r7, r0, 113           # 'q' -> double quote (34)
    beq r6, r7, se_esc_q
    addi r7, r0, 109           # 'm' -> CR+LF
    beq r6, r7, se_esc_m
    addi r7, r0, 120           # 'x' -> hex byte
    beq r6, r7, se_esc_x
    # Unknown escape: store the char literally
    jal r0, se_esc_lit

se_esc_a:
    addi r6, r0, 7
    jal r0, se_esc_lit
se_esc_b:
    addi r6, r0, 8
    jal r0, se_esc_lit
se_esc_e:
    addi r6, r0, 27
    jal r0, se_esc_lit
se_esc_f:
    addi r6, r0, 12
    jal r0, se_esc_lit
se_esc_n:
    addi r6, r0, 10
    jal r0, se_esc_lit
se_esc_r:
    addi r6, r0, 13
    jal r0, se_esc_lit
se_esc_t:
    addi r6, r0, 9
    jal r0, se_esc_lit
se_esc_v:
    addi r6, r0, 11
    jal r0, se_esc_lit
se_esc_z:
    addi r6, r0, 0
    jal r0, se_esc_lit
se_esc_q:
    addi r6, r0, 34
    jal r0, se_esc_lit

se_esc_m:
    # CR + LF (two bytes)
    addi r6, r0, 13
    stb r15, r6, 0
    addi r15, r15, 1
    addi r6, r0, 10
    stb r15, r6, 0
    addi r15, r15, 1
    jal r0, se_parse_loop

se_esc_x:
    # Up to two hex digits; only hex digits are consumed, so the closing
    # quote is never taken for one (\x4" is 4, \xZZ is 0 and then ZZ)
    add r8, r0, r0             # r8 = value
    addi r9, r0, 2             # r9 = digits still allowed
se_hex_next:
    beq r9, r0, se_hex_store
    bge r4, r2, se_hex_store   # end of input
    add r5, r1, r4
    ldbu r6, r5, 0
    addi r7, r0, 48            # '0'
    blt r6, r7, se_hex_store
    addi r7, r0, 58            # '9'+1
    blt r6, r7, se_hex_dec
    ori r6, r6, 32             # A-F to a-f
    addi r7, r0, 97            # 'a'
    blt r6, r7, se_hex_store
    addi r7, r0, 103           # 'f'+1
    bge r6, r7, se_hex_store
    addi r6, r6, -87           # 'a'-10
    jal r0, se_hex_add
se_hex_dec:
    addi r6, r6, -48
se_hex_add:
    slli r8, r8, 4
    or r8, r8, r6
    addi r4, r4, 1             # consume the digit
    addi r9, r9, -1
    jal r0, se_hex_next

se_hex_store:
    add r6, r8, r0             # r6 = byte value
    jal r0, se_esc_lit         # store it

se_esc_lit:
    # Store r6 at HERE and continue
    stb r15, r6, 0
    addi r15, r15, 1
    jal r0, se_parse_loop

se_found_quote:
    addi r4, r4, 1             # skip past closing "

se_end_parse:
    # Update >IN
    stw r3, r4, 0

    # Branch on mode flag (r12: 0=compile, 1=interpret)
    bne r12, r0, se_interpret_finish

    # === Compile mode finalization ===
    # Calculate string length and store in length cell
    sub r1, r15, r16
    addi r1, r1, -4            # r1 = string length (subtract length cell)
    stw r16, r1, 0             # store length at the reserved cell

    # Pad to 4-byte alignment
    addi r2, r15, 3
    addi r5, r0, -4
    and r15, r2, r5            # r15 = aligned HERE

    # Update HERE
    stw r14, r15, 0
    jal r0, next

    # === Interpret mode finalization ===
se_interpret_finish:
    sub r1, r15, r16           # r1 = length
    # Push ( c-addr u )
    addi r28, r28, -4
    stw r28, r16, 0            # push c-addr
    addi r28, r28, -4
    stw r28, r1, 0             # push length
    jal r0, next

# Word: CATCH ( i*x xt -- j*x 0 | i*x n )
# Save exception frame, EXECUTE xt. If xt returns normally, push 0.
# If THROW fires during xt, restore stacks and push throw code n.
.text
    .align 2
head_catch:
    .word head_squote_escape
    .byte 5
    .ascii "CATCH"
    .align 2
xt_catch:
    .word catch_word
catch_word:
    lui r1, %hi(throw_name)    # no name kept from an error caught before
    addi r1, r1, %lo(throw_name)
    stb r1, r0, 0
    # Pop xt from data stack
    ldw r25, r28, 0            # r25 = xt (W register)
    addi r28, r28, 4           # DSP++

    # Push exception frame onto return stack:
    #   [RSP+36] = old var_catch_frame
    #   [RSP+32] = saved DSP
    #   [RSP+4..28] = input source specification (SOURCE-PTR #TIB >IN SOURCE-ID BLK),
    #                 which THROW restores (9.3.1), and the outer interpreter's
    #                 resume state, which an EVALUATE inside the xt overwrites
    #   [RSP+0] = saved IP (caller's continuation)
    lui r1, %hi(var_catch_frame)
    addi r1, r1, %lo(var_catch_frame)
    ldw r2, r1, 0              # r2 = old catch frame

    addi r27, r27, -4
    stw r27, r2, 0             # push old_catch_frame
    addi r27, r27, -4
    stw r27, r28, 0            # push DSP
    lui r3, %hi(var_source_ptr)
    addi r3, r3, %lo(var_source_ptr)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push var_source_ptr
    lui r3, %hi(var_source_len)
    addi r3, r3, %lo(var_source_len)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push var_source_len
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push var_to_in
    lui r3, %hi(var_source_id)
    addi r3, r3, %lo(var_source_id)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push var_source_id
    lui r3, %hi(var_blk)
    addi r3, r3, %lo(var_blk)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push BLK
    lui r3, %hi(interp_saved_ip)
    addi r3, r3, %lo(interp_saved_ip)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push interp_saved_ip
    lui r3, %hi(interp_resume_target)
    addi r3, r3, %lo(interp_resume_target)
    ldw r4, r3, 0
    addi r27, r27, -4
    stw r27, r4, 0             # push interp_resume_target
    addi r27, r27, -4
    stw r27, r26, 0            # push IP (caller continuation)

    # Set var_catch_frame = RSP (points to saved-IP cell)
    stw r1, r27, 0             # var_catch_frame = RSP

    # Set IP to catch_resume_thread so that when DOCOL saves IP,
    # EXIT will return here to clean up the exception frame.
    lui r26, %hi(catch_resume_thread)
    addi r26, r26, %lo(catch_resume_thread)

    # EXECUTE the xt: jump into its code pointer
    ldw r24, r25, 0            # code pointer = *xt
    jalr r0, r24, 0            # jump to word's code

.text
catch_resume_thread:
    .word xt_catch_resume

    .align 2
xt_catch_resume:
    .word catch_resume_word
catch_resume_word:
    # xt returned normally — pop exception frame
    ldw r2, r27, 0             # pop saved IP
    addi r27, r27, 4
    addi r27, r27, 28          # drop the seven saved input-source / resume cells
    ldw r3, r27, 0             # pop saved DSP (discard — stack is fine)
    addi r27, r27, 4
    ldw r4, r27, 0             # pop old_catch_frame
    addi r27, r27, 4

    # Restore var_catch_frame
    lui r1, %hi(var_catch_frame)
    addi r1, r1, %lo(var_catch_frame)
    stw r1, r4, 0              # var_catch_frame = old value

    # Restore IP to caller's continuation
    add r26, r2, r0

    # Push 0 (no exception)
    addi r28, r28, -4
    stw r28, r0, 0             # push 0

    jal r0, next

# Word: THROW ( k*x n -- k*x | i*x n )
# If n=0, drop and continue. If n!=0 and a CATCH frame exists, unwind.
# If no frame, ABORT.
.text
    .align 2
head_throw:
    .word head_catch
    .byte 5
    .ascii "THROW"
    .align 2
xt_throw:
    .word throw_word
throw_word:
    ldw r1, r28, 0             # r1 = n (throw code)
    addi r28, r28, 4           # pop n
throw_r1:                      # the kernel's own errors come here, the code in r1

    # If n=0, just continue
    beq r1, r0, throw_zero

    # Check for catch frame
    lui r2, %hi(var_catch_frame)
    addi r2, r2, %lo(var_catch_frame)
    ldw r3, r2, 0              # r3 = var_catch_frame
    beq r3, r0, throw_no_catch

    # Unwind to catch frame
    add r27, r3, r0            # RSP = var_catch_frame

    # Pop exception frame
    ldw r26, r27, 0            # IP = saved IP
    addi r27, r27, 4
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(interp_resume_target)
    addi r3, r3, %lo(interp_resume_target)
    stw r3, r4, 0              # restore interp_resume_target
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(interp_saved_ip)
    addi r3, r3, %lo(interp_saved_ip)
    stw r3, r4, 0              # restore interp_saved_ip
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(var_blk)
    addi r3, r3, %lo(var_blk)
    stw r3, r4, 0              # restore BLK
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(var_source_id)
    addi r3, r3, %lo(var_source_id)
    stw r3, r4, 0              # restore var_source_id
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(var_to_in)
    addi r3, r3, %lo(var_to_in)
    stw r3, r4, 0              # restore var_to_in
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(var_source_len)
    addi r3, r3, %lo(var_source_len)
    stw r3, r4, 0              # restore var_source_len
    ldw r4, r27, 0
    addi r27, r27, 4
    lui r3, %hi(var_source_ptr)
    addi r3, r3, %lo(var_source_ptr)
    stw r3, r4, 0              # restore var_source_ptr
    ldw r28, r27, 0            # DSP = saved DSP
    addi r27, r27, 4
    ldw r4, r27, 0             # old_catch_frame
    addi r27, r27, 4

    # Restore var_catch_frame
    stw r2, r4, 0              # var_catch_frame = old value

    # Push throw code onto restored data stack
    addi r28, r28, -4
    stw r28, r1, 0             # push n

    jal r0, next

throw_zero:
    jal r0, next

throw_no_catch:
    # No catch frame: reset, and QUIT-HOOK reports it
    jal r0, abort_reset

# ======================================================================
# Search-Order Word Set
# ======================================================================

# Word: FORTH-WORDLIST ( -- wid )
# Returns the wid for the standard FORTH wordlist (= &var_latest)
.text
    .align 2
head_forth_wl:
    .word head_throw
    .byte 14
    .ascii "FORTH-WORDLIST"
    .align 2
xt_forth_wl:
    .word forth_wl_word
forth_wl_word:
    lui r1, %hi(var_latest)
    addi r1, r1, %lo(var_latest)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: GET-CURRENT ( -- wid )
# Return the compilation wordlist identifier
.text
    .align 2
head_get_current:
    .word head_forth_wl
    .byte 11
    .ascii "GET-CURRENT"
    .align 2
xt_get_current:
    .word get_current_word
get_current_word:
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: SET-CURRENT ( wid -- )
# Set the compilation wordlist
.text
    .align 2
head_set_current:
    .word head_get_current
    .byte 11
    .ascii "SET-CURRENT"
    .align 2
xt_set_current:
    .word set_current_word
set_current_word:
    ldw r1, r28, 0
    addi r28, r28, 4
    lui r2, %hi(var_compilation_wid)
    addi r2, r2, %lo(var_compilation_wid)
    stw r2, r1, 0
    jal r0, next

# Word: GET-ORDER ( -- widn ... wid1 n )
# Return the current search order
.text
    .align 2
head_get_order:
    .word head_set_current
    .byte 9
    .ascii "GET-ORDER"
    .align 2
xt_get_order:
    .word get_order_word
get_order_word:
    lui r1, %hi(search_order)
    addi r1, r1, %lo(search_order)
    lui r2, %hi(search_order_count)
    addi r2, r2, %lo(search_order_count)
    ldw r2, r2, 0          # r2 = count
    # Push entries in reverse order: search_order[count-1] first, [0] last
    add r3, r2, r0         # r3 = i = count
get_order_loop:
    beq r3, r0, get_order_done
    addi r3, r3, -1
    add r4, r3, r3
    add r4, r4, r4         # r4 = i * 4
    add r4, r1, r4         # r4 = &search_order[i]
    ldw r5, r4, 0          # r5 = wid
    addi r28, r28, -4
    stw r28, r5, 0
    jal r0, get_order_loop
get_order_done:
    # Push count
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: SET-ORDER ( widn ... wid1 n -- )
# Set the search order. If n = -1, set default (FORTH-WORDLIST only).
.text
    .align 2
head_set_order:
    .word head_get_order
    .byte 9
    .ascii "SET-ORDER"
    .align 2
xt_set_order:
    .word set_order_word
set_order_word:
    ldw r1, r28, 0         # r1 = n
    addi r28, r28, 4
    # Check for n = -1 (minimum search order)
    addi r2, r0, -1
    bne r1, r2, set_order_normal
    # n = -1: set default order [FORTH-WORDLIST]
    lui r2, %hi(search_order)
    addi r2, r2, %lo(search_order)
    lui r3, %hi(var_latest)
    addi r3, r3, %lo(var_latest)
    stw r2, r3, 0          # search_order[0] = &var_latest
    lui r2, %hi(search_order_count)
    addi r2, r2, %lo(search_order_count)
    addi r3, r0, 1
    stw r2, r3, 0          # count = 1
    jal r0, next
set_order_normal:
    addi r2, r0, 8
    bge r2, r1, set_order_fits
    addi r1, r0, -49           # more than the eight slots: search-order overflow
    jal r0, throw_r1
set_order_fits:
    # Pop n wids from stack into search_order[0..n-1]
    # Stack has: wid1 (top) ... widn (deepest). wid1 goes to [0].
    lui r2, %hi(search_order)
    addi r2, r2, %lo(search_order)
    add r3, r0, r0         # i = 0
set_order_loop:
    bge r3, r1, set_order_done
    ldw r4, r28, 0         # pop wid
    addi r28, r28, 4
    add r5, r3, r3
    add r5, r5, r5         # i * 4
    add r5, r2, r5
    stw r5, r4, 0          # search_order[i] = wid
    addi r3, r3, 1
    jal r0, set_order_loop
set_order_done:
    lui r2, %hi(search_order_count)
    addi r2, r2, %lo(search_order_count)
    stw r2, r1, 0          # count = n
    jal r0, next

# Word: SEARCH-WORDLIST ( c-addr u wid -- 0 | xt 1 | xt -1 )
# Search a single wordlist for name c-addr/u
.text
    .align 2
head_search_wl:
    .word head_set_order
    .byte 15
    .ascii "SEARCH-WORDLIST"
    .align 2
xt_search_wl:
    .word search_wl_word
search_wl_word:
    ldw r5, r28, 0         # r5 = wid
    ldw r2, r28, 4         # r2 = u (length)
    ldw r3, r28, 8         # r3 = c-addr
    addi r28, r28, 12      # pop 3 items
    jal r31, dict_find     # r5 = header or 0
    beq r5, r0, search_wl_fail
    ldbu r6, r5, 4         # len/flags
    addi r7, r0, 0x1F
    and r8, r6, r7
    addi r5, r5, 5
    add r5, r5, r8
    addi r5, r5, 3
    addi r10, r0, -4
    and r5, r5, r10        # r5 = XT (aligned)
    addi r28, r28, -4
    stw r28, r5, 0         # xt
    addi r10, r0, 0x80
    and r6, r6, r10
    beq r6, r0, search_wl_not_imm
    addi r6, r0, 1         # IMMEDIATE
    jal r0, search_wl_push_flag
search_wl_not_imm:
    addi r6, r0, -1        # normal (non-immediate)
search_wl_push_flag:
    addi r28, r28, -4
    stw r28, r6, 0
    jal r0, next
search_wl_fail:
    addi r28, r28, -4
    stw r28, r0, 0         # push 0 (not found)
    jal r0, next

# Word: WORDLIST ( -- wid )
# Create a new empty wordlist: two cells at HERE, the wid's head (0, no
# word yet) and a link to the word list made before it, so that MARKER
# can find every word list there is.
.text
    .align 2
head_wordlist:
    .word head_search_wl
    .byte 8
    .ascii "WORDLIST"
    .align 2
xt_wordlist:
    .word wordlist_word
wordlist_word:
    lui r1, %hi(var_here)
    addi r1, r1, %lo(var_here)
    ldw r2, r1, 0          # r2 = HERE
    stw r2, r0, 0          # [HERE] = 0 (empty wordlist)
    lui r4, %hi(var_wordlists)
    addi r4, r4, %lo(var_wordlists)
    ldw r5, r4, 0
    stw r2, r5, 4          # [HERE+4] = the word list made before
    stw r4, r2, 0          # (WORDLISTS) = this one
    addi r3, r2, 8
    stw r1, r3, 0          # HERE += 8
    addi r28, r28, -4
    stw r28, r2, 0         # push wid (= old HERE)
    jal r0, next

# Word: (WORDLISTS) ( -- a-addr ) the last word list WORDLIST made; each
# wid's next cell links to the one before (FORTH-WORDLIST is not among them)
.text
    .align 2
head_wordlists:
    .word head_wordlist
    .byte 11
    .ascii "(WORDLISTS)"
    .align 2
xt_wordlists:
    .word wordlists_word
wordlists_word:
    lui r1, %hi(var_wordlists)
    addi r1, r1, %lo(var_wordlists)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: MOVE ( src dest u -- ) Copy u bytes; handles overlapping regions
.text
    .align 2
head_move:
    .word head_wordlists
    .byte 4
    .ascii "MOVE"
    .align 2
xt_move:
    .word move_word
move_word:
    ldw r5, r28, 0        # r5 = u (count)
    ldw r3, r28, 4        # r3 = dest
    ldw r4, r28, 8        # r4 = src
    addi r28, r28, 12     # pop 3 items
    beq r5, r0, .Lmove_done
    jal memmove            # memmove(dest, src, n)
.Lmove_done:
    jal r0, next

# Word: SEARCH ( a1 u1 a2 u2 -- a3 u3 flag )
# Find first occurrence of string a2/u2 within a1/u1.
# On match: a3/u3 is the remaining haystack from the match; flag=1.
# On miss:  a3/u3 is the original a1/u1; flag=0.
# Empty needle (u2=0): match at start, flag=1.
.text
    .align 2
head_search:
    .word head_move
    .byte 6
    .ascii "SEARCH"
    .align 2
xt_search:
    .word search_word
search_word:
    ldw r11, r28, 0        # r11 = u2 (needle len)
    ldw r12, r28, 4        # r12 = a2 (needle)
    ldw r13, r28, 8        # r13 = u1 (haystack len)
    ldw r14, r28, 12       # r14 = a1 (haystack)
    addi r28, r28, 16      # pop 4

    # Empty needle => match at start
    beq r11, r0, search_hit_start

    # Needle longer than haystack => miss
    bltu r13, r11, search_miss

    # positions = u1 - u2 + 1
    sub r15, r13, r11
    addi r15, r15, 1
    add r16, r0, r0        # i = 0

search_scan:
    bge r16, r15, search_miss
    # memcmp(a1+i, a2, u2) — state kept in callee-saved r11-r16
    add r3, r14, r16       # s1
    add r4, r12, r0        # s2
    add r5, r11, r0        # n
    jal memcmp
    beq r1, r0, search_hit
    addi r16, r16, 1
    jal r0, search_scan

search_hit:
    add r17, r14, r16      # a3 = a1 + i
    sub r18, r13, r16      # u3 = u1 - i
    addi r28, r28, -4
    stw r28, r17, 0        # a3
    addi r28, r28, -4
    stw r28, r18, 0        # u3
    addi r28, r28, -4
    addi r1, r0, -1          # true is -1 (it was 1)
    stw r28, r1, 0         # flag = 1
    jal r0, next

search_hit_start:
    addi r28, r28, -4
    stw r28, r14, 0        # a3 = a1
    addi r28, r28, -4
    stw r28, r13, 0        # u3 = u1
    addi r28, r28, -4
    addi r1, r0, -1          # true is -1 (it was 1)
    stw r28, r1, 0         # flag = 1
    jal r0, next

search_miss:
    addi r28, r28, -4
    stw r28, r14, 0        # a3 = original a1
    addi r28, r28, -4
    stw r28, r13, 0        # u3 = original u1
    addi r28, r28, -4
    stw r28, r0, 0         # flag = 0
    jal r0, next

# ----------------------------------------------------------------------
# Tube service primitives (docs/TUBE.md). Thin wrappers over the C
# guest API in runtime/tube_mmio.c; r26-r28 are callee-saved in the
# C ABI so the VM registers survive the calls (same as KEY/getchar).
# The friendly vec vocabulary (MOVE DRAW INTEN PRESENT ...) is Forth,
# in tube.fth.
# ----------------------------------------------------------------------

# Word: TUBE-INIT ( -- ior ) negotiate the service; 0 = granted
.text
    .align 2
head_tube_init:
    .word head_search
    .byte 9
    .ascii "TUBE-INIT"
    .align 2
xt_tube_init:
    .word tube_init_word
tube_init_word:
    jal tube_init
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-OPEN ( mode -- ior ) open a mode (1=vec)
.text
    .align 2
head_tube_open:
    .word head_tube_init
    .byte 9
    .ascii "TUBE-OPEN"
    .align 2
xt_tube_open:
    .word tube_open_word
tube_open_word:
    ldw r3, r28, 0
    jal tube_open
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-CLOSE ( -- ior )
.text
    .align 2
head_tube_close:
    .word head_tube_open
    .byte 10
    .ascii "TUBE-CLOSE"
    .align 2
xt_tube_close:
    .word tube_close_word
tube_close_word:
    jal tube_close
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-PRESENT ( addr words gen -- ior ) ship a display list
.text
    .align 2
head_tube_present:
    .word head_tube_close
    .byte 12
    .ascii "TUBE-PRESENT"
    .align 2
xt_tube_present:
    .word tube_present_word
tube_present_word:
    ldw r5, r28, 0         # gen (TOS)
    ldw r4, r28, 4         # word count
    ldw r3, r28, 8         # list address
    addi r28, r28, 8       # pop two; result reuses the third slot
    jal tube_present
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-INFO ( -- u ) packed info; 0 if not granted
.text
    .align 2
head_tube_info:
    .word head_tube_present
    .byte 9
    .ascii "TUBE-INFO"
    .align 2
xt_tube_info:
    .word tube_info_word
tube_info_word:
    jal tube_info
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-STATUS ( -- u ) packed status
.text
    .align 2
head_tube_status:
    .word head_tube_info
    .byte 11
    .ascii "TUBE-STATUS"
    .align 2
xt_tube_status:
    .word tube_status_word
tube_status_word:
    jal tube_status
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TUBE-KEYS ( addr nbytes -- n ) copy viewer key events
.text
    .align 2
head_tube_keys:
    .word head_tube_status
    .byte 9
    .ascii "TUBE-KEYS"
    .align 2
xt_tube_keys:
    .word tube_keys_word
tube_keys_word:
    ldw r4, r28, 0         # nbytes (TOS)
    ldw r3, r28, 4         # addr
    addi r28, r28, 4       # pop one; result reuses the other slot
    jal tube_keys
    stw r28, r1, 0
    jal r0, next

# ----------------------------------------------------------------------
# Running programs: files as the input source, and what QUIT does
# ----------------------------------------------------------------------

# Word: (EVALUATE) ( c-addr u id -- ) EVALUATE with SOURCE-ID id: a line
# of the file INCLUDE-FILE reads (11.6.1.1717)
.text
    .align 2
head_paren_evaluate:
    .word head_tube_keys
    .byte 10
    .ascii "(EVALUATE)"
    .align 2
xt_paren_evaluate:
    .word paren_evaluate_word

# Word: QUIT-HOOK ( -- a-addr ) variable: an xt run each time QUIT, ABORT
# or an uncaught THROW returns to the user input device; the prelude's
# closes the files being included and reports the error
.text
    .align 2
head_quit_hook:
    .word head_paren_evaluate
    .byte 9
    .ascii "QUIT-HOOK"
    .align 2
xt_quit_hook:
    .word quit_hook_word
quit_hook_word:
    lui r1, %hi(var_quit_hook)
    addi r1, r1, %lo(var_quit_hook)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: THROW-CODE ( -- n ) the code of the THROW no CATCH took, -1 for
# ABORT; 0 after QUIT
.text
    .align 2
head_throw_code:
    .word head_quit_hook
    .byte 10
    .ascii "THROW-CODE"
    .align 2
xt_throw_code:
    .word throw_code_word
throw_code_word:
    lui r1, %hi(var_throw_code)
    addi r1, r1, %lo(var_throw_code)
    ldw r1, r1, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: RP@ ( -- addr ) the return stack pointer: which INCLUDE-FILE
# frames a THROW has left behind
.text
    .align 2
head_rp_fetch:
    .word head_throw_code
    .byte 3
    .ascii "RP@"
    .align 2
xt_rp_fetch:
    .word rp_fetch_word
rp_fetch_word:
    addi r28, r28, -4
    stw r28, r27, 0
    jal r0, next

# Word: (TOKEN) ( -- c-addr ) where the token (WORD) last parsed starts in
# the input, as written: (WORD) gives it uppercased; NUMBER-HOOK reads 'c'
# from here
.text
    .align 2
head_paren_token:
    .word head_rp_fetch
    .byte 7
    .ascii "(TOKEN)"
    .align 2
xt_paren_token:
    .word paren_token_word
paren_token_word:
    lui r1, %hi(var_token)
    addi r1, r1, %lo(var_token)
    ldw r1, r1, 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: (SLIT) ( -- c-addr u ) the runtime of a string literal, its length
# and characters inline after it, padded to a cell; SLITERAL compiles it
.text
    .align 2
head_slit:
    .word head_paren_token
    .byte 6
    .ascii "(SLIT)"
    .align 2
    .word sliteral_word        # the XT: (SLIT)'s own cell

# Word: RESIZE-FILE ( ud fileid -- ior ) (11.6.1.2147)
.text
    .align 2
head_resize_file:
    .word head_slit
    .byte 11
    .ascii "RESIZE-FILE"
    .align 2
xt_resize_file:
    .word resize_file_word
resize_file_word:
    ldw r3, r28, 0             # fileid
    ldw r6, r28, 4             # hi
    ldw r4, r28, 8             # lo
    addi r28, r28, 8
    bne r6, r0, resize_file_fail
    blt r4, r0, resize_file_fail   # ftruncate takes an int
    jal ftruncate
    add r2, r0, r0
    beq r1, r0, resize_file_push
resize_file_fail:
    addi r2, r0, -74           # ior: the code Table 9.1 gives the word
resize_file_push:
    stw r28, r2, 0
    jal r0, next

# Word: FILE-STATUS ( c-addr u -- x ior ) (11.6.2.1524): x is the file's
# mode, as stat gives it
.text
    .align 2
head_file_status:
    .word head_resize_file
    .byte 11
    .ascii "FILE-STATUS"
    .align 2
xt_file_status:
    .word file_status_word
file_status_word:
    ldw r4, r28, 0             # u
    ldw r5, r28, 4             # c-addr
    addi r7, r0, 512
    bgeu r4, r7, file_status_fail
    lui r8, %hi(file_path_buf)
    addi r8, r8, %lo(file_path_buf)
    add r9, r0, r0
file_status_copy:
    bgeu r9, r4, file_status_copied
    add r10, r5, r9
    ldbu r11, r10, 0
    add r10, r8, r9
    stb r10, r11, 0
    addi r9, r9, 1
    jal r0, file_status_copy
file_status_copied:
    add r10, r8, r4
    stb r10, r0, 0
    add r3, r8, r0
    lui r4, %hi(file_stat_buf)
    addi r4, r4, %lo(file_stat_buf)
    jal stat
    bne r1, r0, file_status_fail
    lui r4, %hi(file_stat_buf)
    addi r4, r4, %lo(file_stat_buf)
    ldw r1, r4, 16             # st_mode
    add r2, r0, r0
    jal r0, file_status_push
file_status_fail:
    add r1, r0, r0
    addi r2, r0, -67           # ior: the code Table 9.1 gives the word
file_status_push:
    stw r28, r1, 4
    stw r28, r2, 0
    jal r0, next

# Word: KEY? ( -- flag ) (10.6.1.1755): a character is waiting on the
# standard input (poll; what the C library has read ahead it cannot see)
.text
    .align 2
head_key_question:
    .word head_file_status
    .byte 4
    .ascii "KEY?"
    .align 2
xt_key_question:
    .word key_question_word
key_question_word:
    lui r3, %hi(file_stat_buf)
    addi r3, r3, %lo(file_stat_buf)
    stw r3, r0, 0              # fd 0
    addi r4, r0, 1
    stw r3, r4, 4              # events POLLIN, revents 0
    addi r4, r0, 1             # one descriptor
    add r5, r0, r0             # no waiting
    jal poll
    slt r1, r0, r1             # 1 if ready
    sub r1, r0, r1             # -1 or 0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: TIME&DATE ( -- +n1 +n2 +n3 +n4 +n5 +n6 ) (10.6.2.2292): second,
# minute, hour, day, month (1-12) and year, the local time
.text
    .align 2
head_time_date:
    .word head_key_question
    .byte 9
    .ascii "TIME&DATE"
    .align 2
xt_time_date:
    .word time_date_word
time_date_word:
    lui r3, %hi(file_stat_buf)
    addi r3, r3, %lo(file_stat_buf)
    jal time                   # time(&t): t in file_stat_buf
    lui r3, %hi(file_stat_buf)
    addi r3, r3, %lo(file_stat_buf)
    jal localtime
    ldw r2, r1, 0              # tm_sec
    addi r28, r28, -24
    stw r28, r2, 20
    ldw r2, r1, 4              # tm_min
    stw r28, r2, 16
    ldw r2, r1, 8              # tm_hour
    stw r28, r2, 12
    ldw r2, r1, 12             # tm_mday
    stw r28, r2, 8
    ldw r2, r1, 16             # tm_mon, from 0
    addi r2, r2, 1
    stw r28, r2, 4
    ldw r2, r1, 20             # tm_year, from 1900
    addi r2, r2, 1900
    stw r28, r2, 0
    jal r0, next

# ----------------------------------------------------------------------
# The Memory-Allocation word set (14.6.1): the C library's heap
# ----------------------------------------------------------------------

# Word: ALLOCATE ( u -- a-addr ior )
.text
    .align 2
head_allocate:
    .word head_time_date
    .byte 8
    .ascii "ALLOCATE"
    .align 2
xt_allocate:
    .word allocate_word
allocate_word:
    ldw r3, r28, 0
    bne r3, r0, allocate_some
    addi r3, r0, 1             # 0 bytes: an address all the same, one FREE takes
allocate_some:
    jal malloc
    stw r28, r1, 0
    add r2, r0, r0
    bne r1, r0, allocate_push
    addi r2, r0, -59           # ior: the code Table 9.1 gives the word
allocate_push:
    addi r28, r28, -4
    stw r28, r2, 0
    jal r0, next

# Word: FREE ( a-addr -- ior )
.text
    .align 2
head_free:
    .word head_allocate
    .byte 4
    .ascii "FREE"
    .align 2
xt_free:
    .word free_word
free_word:
    ldw r3, r28, 0
    jal free
    stw r28, r0, 0
    jal r0, next

# Word: RESIZE ( a-addr1 u -- a-addr2 ior ): when it fails, a-addr1 is
# still the region, unchanged, and a-addr2 is a-addr1
.text
    .align 2
head_resize:
    .word head_free
    .byte 6
    .ascii "RESIZE"
    .align 2
xt_resize:
    .word resize_word
resize_word:
    ldw r4, r28, 0
    ldw r3, r28, 4
    bne r4, r0, resize_some
    addi r4, r0, 1
resize_some:
    jal realloc
    add r2, r0, r0
    bne r1, r0, resize_push
    ldw r1, r28, 4             # failed: the region it had
    addi r2, r0, -61           # ior: the code Table 9.1 gives the word
resize_push:
    stw r28, r1, 4
    stw r28, r2, 0
    jal r0, next

# Word: CF-DEPTH ( -- a-addr ) and CF-STACK ( -- c-addr ): the compiler's
# control-flow tags (a byte each, 1 orig, 2 dest), which CS-PICK and
# CS-ROLL move with the items
.text
    .align 2
head_cf_depth:
    .word head_resize
    .byte 8
    .ascii "CF-DEPTH"
    .align 2
    .word cf_depth_word
cf_depth_word:
    lui r1, %hi(var_cf_sp)
    addi r1, r1, %lo(var_cf_sp)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next
.text
    .align 2
head_cf_stack:
    .word head_cf_depth
    .byte 8
    .ascii "CF-STACK"
    .align 2
    .word cf_stack_word
cf_stack_word:
    lui r1, %hi(cf_stack)
    addi r1, r1, %lo(cf_stack)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: BLK ( -- a-addr ) the block being interpreted, 0 if none; part of
# the input source specification, which EVALUATE, (EVALUATE) and CATCH
# save and restore
.text
    .align 2
head_blk:
    .word head_cf_stack
    .byte 3
    .ascii "BLK"
    .align 2
    .word blk_word
blk_word:
    lui r1, %hi(var_blk)
    addi r1, r1, %lo(var_blk)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: LOCALS-LIST ( -- a-addr ) the headers of the definition's locals,
# which FIND searches before the search order; the prelude's Locals set
# builds them
.text
    .align 2
head_locals_list:
    .word head_blk
    .byte 11
    .ascii "LOCALS-LIST"
    .align 2
    .word locals_list_word
locals_list_word:
    lui r1, %hi(var_locals)
    addi r1, r1, %lo(var_locals)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# ----------------------------------------------------------------------
# The Floating-Point word set's primitives (12.6): IEEE doubles on a
# stack of their own, 1024 deep, growing down from fstack_top; the rest
# of the set is in the prelude.  fpop_a pops into the pair (r4,r5),
# fpop_b into (r6,r7), fpush pushes (r1,r2), where C returns a double;
# link r31, clobbering r9-r11.  An empty stack THROWs -45, a full one -44.
# ----------------------------------------------------------------------
fpop_a:
    lui r9, %hi(var_fsp)
    addi r9, r9, %lo(var_fsp)
    ldw r10, r9, 0
    lui r11, %hi(fstack_top)
    addi r11, r11, %lo(fstack_top)
    bgeu r10, r11, fs_underflow
    ldw r4, r10, 0
    ldw r5, r10, 4
    addi r10, r10, 8
    stw r9, r10, 0
    jalr r0, r31, 0
fpop_b:
    lui r9, %hi(var_fsp)
    addi r9, r9, %lo(var_fsp)
    ldw r10, r9, 0
    lui r11, %hi(fstack_top)
    addi r11, r11, %lo(fstack_top)
    bgeu r10, r11, fs_underflow
    ldw r6, r10, 0
    ldw r7, r10, 4
    addi r10, r10, 8
    stw r9, r10, 0
    jalr r0, r31, 0
fpush:
    lui r9, %hi(var_fsp)
    addi r9, r9, %lo(var_fsp)
    ldw r10, r9, 0
    addi r10, r10, -8
    lui r11, %hi(fstack)
    addi r11, r11, %lo(fstack)
    bltu r10, r11, fs_overflow
    stw r10, r1, 0
    stw r10, r2, 4
    stw r9, r10, 0
    jalr r0, r31, 0
fs_underflow:
    addi r1, r0, -45
    jal r0, throw_r1
fs_overflow:
    addi r1, r0, -44
    jal r0, throw_r1

.text
    .align 2
head_fplus:
    .word head_locals_list
    .byte 2
    .ascii "F+"
    .align 2
    .word fplus_word
fplus_word:
    jal r31, fpop_b
    jal r31, fpop_a
    fadd.d r4, r4, r6
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fminus:
    .word head_fplus
    .byte 2
    .ascii "F-"
    .align 2
    .word fminus_word
fminus_word:
    jal r31, fpop_b
    jal r31, fpop_a
    fsub.d r4, r4, r6
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fstar:
    .word head_fminus
    .byte 2
    .ascii "F*"
    .align 2
    .word fstar_word
fstar_word:
    jal r31, fpop_b
    jal r31, fpop_a
    fmul.d r4, r4, r6
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fslash:
    .word head_fstar
    .byte 2
    .ascii "F/"
    .align 2
    .word fslash_word
fslash_word:
    jal r31, fpop_b
    jal r31, fpop_a
    fdiv.d r4, r4, r6
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fsqrt:
    .word head_fslash
    .byte 5
    .ascii "FSQRT"
    .align 2
    .word fsqrt_word
fsqrt_word:
    jal r31, fpop_a
    fsqrt.d r4, r4, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fnegate:
    .word head_fsqrt
    .byte 7
    .ascii "FNEGATE"
    .align 2
    .word fnegate_word
fnegate_word:
    jal r31, fpop_a
    fneg.d r4, r4, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fabs:
    .word head_fnegate
    .byte 4
    .ascii "FABS"
    .align 2
    .word fabs_word
fabs_word:
    jal r31, fpop_a
    fabs.d r4, r4, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fzless:
    .word head_fabs
    .byte 3
    .ascii "F0<"
    .align 2
    .word fzless_word
fzless_word:
    jal r31, fpop_a
    add r6, r0, r0
    add r7, r0, r0
    flt.d r1, r4, r6
    sub r1, r0, r1             # 1 -> -1
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

.text
    .align 2
head_fzequal:
    .word head_fzless
    .byte 3
    .ascii "F0="
    .align 2
    .word fzequal_word
fzequal_word:
    jal r31, fpop_a
    add r6, r0, r0
    add r7, r0, r0
    feq.d r1, r4, r6
    sub r1, r0, r1             # 1 -> -1
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

.text
    .align 2
head_fless:
    .word head_fzequal
    .byte 2
    .ascii "F<"
    .align 2
    .word fless_word
fless_word:
    jal r31, fpop_b
    jal r31, fpop_a
    flt.d r1, r4, r6
    sub r1, r0, r1             # 1 -> -1
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

.text
    .align 2
head_dtof:
    .word head_fless
    .byte 3
    .ascii "D>F"
    .align 2
    .word dtof_word
dtof_word:
    ldw r5, r28, 0             # hi
    ldw r4, r28, 4             # lo
    addi r28, r28, 8
    fcvt.d.l r4, r4, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_ftod:
    .word head_dtof
    .byte 3
    .ascii "F>D"
    .align 2
    .word ftod_word
ftod_word:
    jal r31, fpop_a
    fcvt.l.d r4, r4, r0
    addi r28, r28, -8
    stw r28, r4, 4             # lo
    stw r28, r5, 0             # hi
    jal r0, next

.text
    .align 2
head_stof:
    .word head_ftod
    .byte 3
    .ascii "S>F"
    .align 2
    .word stof_word
stof_word:
    ldw r3, r28, 0
    addi r28, r28, 4
    fcvt.d.w r4, r3, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_ftos:
    .word head_stof
    .byte 3
    .ascii "F>S"
    .align 2
    .word ftos_word
ftos_word:
    jal r31, fpop_a
    fcvt.w.d r1, r4, r0
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

.text
    .align 2
head_ffetch:
    .word head_ftos
    .byte 2
    .ascii "F@"
    .align 2
    .word ffetch_word
ffetch_word:
    ldw r3, r28, 0
    addi r28, r28, 4
    ldw r1, r3, 0
    ldw r2, r3, 4
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fstore:
    .word head_ffetch
    .byte 2
    .ascii "F!"
    .align 2
    .word fstore_word
fstore_word:
    jal r31, fpop_a
    ldw r1, r28, 0
    addi r28, r28, 4
    stw r1, r4, 0
    stw r1, r5, 4
    jal r0, next

.text
    .align 2
head_sffetch:
    .word head_fstore
    .byte 3
    .ascii "SF@"
    .align 2
    .word sffetch_word
sffetch_word:
    ldw r3, r28, 0
    addi r28, r28, 4
    ldw r3, r3, 0
    fcvt.d.s r4, r3, r0
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_sfstore:
    .word head_sffetch
    .byte 3
    .ascii "SF!"
    .align 2
    .word sfstore_word
sfstore_word:
    jal r31, fpop_a
    fcvt.s.d r3, r4, r0
    ldw r1, r28, 0
    addi r28, r28, 4
    stw r1, r3, 0
    jal r0, next

.text
    .align 2
head_fdrop:
    .word head_sfstore
    .byte 5
    .ascii "FDROP"
    .align 2
    .word fdrop_word
fdrop_word:
    jal r31, fpop_a
    jal r0, next

.text
    .align 2
head_fdup:
    .word head_fdrop
    .byte 4
    .ascii "FDUP"
    .align 2
    .word fdup_word
fdup_word:
    jal r31, fpop_a
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fswap:
    .word head_fdup
    .byte 5
    .ascii "FSWAP"
    .align 2
    .word fswap_word
fswap_word:
    jal r31, fpop_b
    jal r31, fpop_a
    add r1, r6, r0
    add r2, r7, r0
    jal r31, fpush
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fover:
    .word head_fswap
    .byte 5
    .ascii "FOVER"
    .align 2
    .word fover_word
fover_word:
    jal r31, fpop_b
    jal r31, fpop_a
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    add r1, r6, r0
    add r2, r7, r0
    jal r31, fpush
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_frot:
    .word head_fover
    .byte 4
    .ascii "FROT"
    .align 2
    .word frot_word
frot_word:
    jal r31, fpop_b            # r3
    add r12, r6, r0
    add r13, r7, r0
    jal r31, fpop_b            # r2
    jal r31, fpop_a            # r1
    add r1, r6, r0
    add r2, r7, r0
    jal r31, fpush
    add r1, r12, r0
    add r2, r13, r0
    jal r31, fpush
    add r1, r4, r0
    add r2, r5, r0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_flit:
    .word head_frot
    .byte 6
    .ascii "(FLIT)"
    .align 2
    .word flit_word
flit_word:
    ldw r1, r26, 0
    ldw r2, r26, 4
    addi r26, r26, 8
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fsp:
    .word head_flit
    .byte 5
    .ascii "(FSP)"
    .align 2
    .word fsp_word
fsp_word:
    lui r1, %hi(var_fsp)
    addi r1, r1, %lo(var_fsp)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

.text
    .align 2
head_flibm1:
    .word head_fsp
    .byte 8
    .ascii "(FLIBM1)"
    .align 2
    .word flibm1_word
flibm1_word:
    ldw r1, r28, 0             # ( n -- ) ( F: r1 -- r2 ): libm1_table[n](r1)
    addi r28, r28, 4
    add r1, r1, r1
    add r1, r1, r1
    lui r2, %hi(libm1_table)
    addi r2, r2, %lo(libm1_table)
    add r1, r1, r2
    ldw r12, r1, 0
    jal r31, fpop_a
    add r3, r4, r0
    add r4, r5, r0
    jalr r31, r12, 0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_flibm2:
    .word head_flibm1
    .byte 8
    .ascii "(FLIBM2)"
    .align 2
    .word flibm2_word
flibm2_word:
    ldw r1, r28, 0             # ( n -- ) ( F: r1 r2 -- r3 ): libm2_table[n](r1, r2)
    addi r28, r28, 4
    add r1, r1, r1
    add r1, r1, r1
    lui r2, %hi(libm2_table)
    addi r2, r2, %lo(libm2_table)
    add r1, r1, r2
    ldw r12, r1, 0
    jal r31, fpop_b
    jal r31, fpop_a
    add r3, r4, r0
    add r4, r5, r0
    add r5, r6, r0
    add r6, r7, r0
    jalr r31, r12, 0
    jal r31, fpush
    jal r0, next

.text
    .align 2
head_fdtoa:
    .word head_flibm2
    .byte 7
    .ascii "(FDTOA)"
    .align 2
    .word fdtoa_word
fdtoa_word:
    # ( n -- c-addr u decpt sign ) ( F: r -- ): dtoa mode 2, n digits at most;
    # the string is dtoa's, given back with (FREEDTOA)
    jal r31, fpop_a
    add r3, r4, r0
    add r4, r5, r0
    ldw r6, r28, 0
    addi r28, r28, 4
    addi r5, r0, 2
    lui r7, %hi(fdtoa_decpt)
    addi r7, r7, %lo(fdtoa_decpt)
    lui r8, %hi(fdtoa_sign)
    addi r8, r8, %lo(fdtoa_sign)
    lui r9, %hi(fdtoa_rve)
    addi r9, r9, %lo(fdtoa_rve)
    jal dtoa
    lui r9, %hi(fdtoa_rve)
    addi r9, r9, %lo(fdtoa_rve)
    ldw r2, r9, 0
    sub r2, r2, r1
    addi r28, r28, -16
    stw r28, r1, 12
    stw r28, r2, 8
    lui r7, %hi(fdtoa_decpt)
    addi r7, r7, %lo(fdtoa_decpt)
    ldw r7, r7, 0
    stw r28, r7, 4
    lui r8, %hi(fdtoa_sign)
    addi r8, r8, %lo(fdtoa_sign)
    ldw r8, r8, 0
    sub r8, r0, r8
    stw r28, r8, 0
    jal r0, next

.text
    .align 2
head_freedtoa:
    .word head_fdtoa
    .byte 10
    .ascii "(FREEDTOA)"
    .align 2
    .word freedtoa_word
freedtoa_word:
    ldw r3, r28, 0
    addi r28, r28, 4
    jal freedtoa
    jal r0, next

.text
    .align 2
head_fstrtod:
    .word head_freedtoa
    .byte 8
    .ascii "(STRTOD)"
    .align 2
    .word fstrtod_word
fstrtod_word:
    # ( c-addr -- c-addr2 ) ( F: -- r ): strtod of a NUL-ended string, and where it stopped
    ldw r3, r28, 0
    lui r4, %hi(fdtoa_rve)
    addi r4, r4, %lo(fdtoa_rve)
    jal strtod
    lui r4, %hi(fdtoa_rve)
    addi r4, r4, %lo(fdtoa_rve)
    ldw r4, r4, 0
    stw r28, r4, 0
    jal r31, fpush
    jal r0, next

# The stacks are the first thing in the data region, and nothing in
# .data may come before them in this file: a push past the data stack's
# deep end writes into read-only memory, where the engine stops it, and
# the return stack's deep end runs into the data stack.  (They were last
# once, and an overflow wrote STATE, BASE, HERE and LATEST in silence.)
.data
    .align 2
dstack_bottom:
    .space 8320            # 2K cells (STACK-CELLS), and 32 for the
dstack_top:                # interpreter's own between a program's words
rstack_bottom:
    .space 8320            # 2K cells (RETURN-STACK-CELLS), and 32 for
rstack_top:                # the interpreter's own frames

.data
    .align 2
libm1_table:                   # (FLIBM1)'s functions, by number
    .word floor, rint, trunc, sin, cos, tan, asin, acos, atan
    .word sinh, cosh, tanh, asinh, acosh, atanh, exp, expm1, log, log1p, log10
libm2_table:                   # (FLIBM2)'s
    .word atan2, pow
var_fsp:        .word fstack_top
fdtoa_decpt:    .word 0
fdtoa_sign:     .word 0
fdtoa_rve:      .word 0
.bss
    .align 3
fstack:         .space 8192
fstack_top:
.text

# CODE and ;CODE (15.6.2.0930, 15.6.2.0470): machine code in data space.
# Generated by forth/tools/gen-codeinterp.py; change that, not this.
# SLOW-32 runs instructions only from the code region, which nothing may
# write (docs/SPEC.md 6.3), so a CODE word's instructions are run by this
# interpreter: the registers in ci_regs, each instruction decoded and done
# by the same instruction on the machine, so the answers are the machine's.
# A code word's xt holds docode, and the address of its code at xt+4 (for
# ;CODE's children, the body is at xt+8).  On entry r25 (W), r26 (IP),
# r27 (RSP), r28 (DSP), r29 and r30 are the machine's, r31 is -4 and the
# rest are 0; `jalr r0, r31, 0` (NEXT, in the assembler) ends it, and r25
# to r28 go back.  An opcode the machine lacks THROWs -21.
# Registers: r23 ci_regs, r24 the program counter, r22 the instruction,
# r21/r20/r19 rd/rs1/rs2 times 4, r17/r18 R[rs1]/R[rs2], r16 the result,
# (r10,r11) (r12,r13) (r14,r15) the pairs, r9 scratch.
# ----------------------------------------------------------------------
.text
    .align 2
docode:
    lui r23, %hi(ci_regs)
    addi r23, r23, %lo(ci_regs)
    addi r9, r0, 4
ci_clear:
    add r10, r23, r9
    stw r10, r0, 0
    addi r9, r9, 4
    addi r10, r0, 100
    bne r9, r10, ci_clear
    stw r23, r25, 100
    stw r23, r26, 104
    stw r23, r27, 108
    stw r23, r28, 112
    stw r23, r29, 116
    stw r23, r30, 120
    addi r9, r0, -4
    stw r23, r9, 124
    stw r23, r0, 0
    ldw r24, r25, 4
ci_loop:
    addi r9, r0, -4
    beq r24, r9, ci_done
    ldw r22, r24, 0
    addi r24, r24, 4
    srli r21, r22, 7
    andi r21, r21, 31
    slli r21, r21, 2
    srli r20, r22, 15
    andi r20, r20, 31
    slli r20, r20, 2
    srli r19, r22, 20
    andi r19, r19, 31
    slli r19, r19, 2
    add r9, r23, r20
    ldw r17, r9, 0
    add r9, r23, r19
    ldw r18, r9, 0
    andi r9, r22, 127
    slli r9, r9, 2
    lui r10, %hi(ci_table)
    addi r10, r10, %lo(ci_table)
    add r9, r9, r10
    ldw r9, r9, 0
    jalr r0, r9, 0
ci_store:
    add r9, r23, r21
    stw r9, r16, 0
    stw r23, r0, 0
    jal r0, ci_loop
ci_store2:
    add r9, r23, r21
    stw r9, r10, 0
    stw r9, r11, 4
    stw r23, r0, 0
    jal r0, ci_loop
ci_done:
    ldw r25, r23, 100
    ldw r26, r23, 104
    ldw r27, r23, 108
    ldw r28, r23, 112
    jal r0, next
ci_illegal:
    ldw r25, r23, 100
    ldw r26, r23, 104
    ldw r27, r23, 108
    ldw r28, r23, 112
    addi r1, r0, -21
    jal r0, throw_r1
# the immediates, into r15: I signed, I unsigned, S, B, J
ci_imm_i:
    srai r15, r22, 20
    jalr r0, r31, 0
ci_imm_iu:
    srli r15, r22, 20
    jalr r0, r31, 0
ci_imm_s:
    srai r15, r22, 25
    slli r15, r15, 5
    srli r14, r22, 7
    andi r14, r14, 31
    or r15, r15, r14
    jalr r0, r31, 0
ci_imm_b:
    srai r15, r22, 31
    slli r15, r15, 12
    srli r14, r22, 7
    andi r14, r14, 1
    slli r14, r14, 11
    or r15, r15, r14
    srli r14, r22, 25
    andi r14, r14, 63
    slli r14, r14, 5
    or r15, r15, r14
    srli r14, r22, 8
    andi r14, r14, 15
    slli r14, r14, 1
    or r15, r15, r14
    jalr r0, r31, 0
ci_imm_j:
    srai r15, r22, 31
    slli r15, r15, 20
    srli r14, r22, 12
    andi r14, r14, 255
    slli r14, r14, 12
    or r15, r15, r14
    srli r14, r22, 20
    andi r14, r14, 1
    slli r14, r14, 11
    or r15, r15, r14
    srli r14, r22, 21
    andi r14, r14, 1023
    slli r14, r14, 1
    or r15, r15, r14
    jalr r0, r31, 0
# the pairs at rs1 and rs2, into (r12,r13) and (r14,r15)
ci_pair1:
    add r9, r23, r20
    ldw r12, r9, 0
    ldw r13, r9, 4
    jalr r0, r31, 0
ci_pair2:
    add r9, r23, r19
    ldw r14, r9, 0
    ldw r15, r9, 4
    jalr r0, r31, 0

ci_op_00:
    add r16, r17, r18
    jal r0, ci_store
ci_op_01:
    sub r16, r17, r18
    jal r0, ci_store
ci_op_02:
    xor r16, r17, r18
    jal r0, ci_store
ci_op_03:
    or r16, r17, r18
    jal r0, ci_store
ci_op_04:
    and r16, r17, r18
    jal r0, ci_store
ci_op_05:
    sll r16, r17, r18
    jal r0, ci_store
ci_op_06:
    srl r16, r17, r18
    jal r0, ci_store
ci_op_07:
    sra r16, r17, r18
    jal r0, ci_store
ci_op_08:
    slt r16, r17, r18
    jal r0, ci_store
ci_op_09:
    sltu r16, r17, r18
    jal r0, ci_store
ci_op_0a:
    mul r16, r17, r18
    jal r0, ci_store
ci_op_0b:
    mulh r16, r17, r18
    jal r0, ci_store
ci_op_0c:
    div r16, r17, r18
    jal r0, ci_store
ci_op_0d:
    rem r16, r17, r18
    jal r0, ci_store
ci_op_0e:
    seq r16, r17, r18
    jal r0, ci_store
ci_op_0f:
    sne r16, r17, r18
    jal r0, ci_store
ci_op_18:
    sgt r16, r17, r18
    jal r0, ci_store
ci_op_19:
    sgtu r16, r17, r18
    jal r0, ci_store
ci_op_1a:
    sle r16, r17, r18
    jal r0, ci_store
ci_op_1b:
    sleu r16, r17, r18
    jal r0, ci_store
ci_op_1c:
    sge r16, r17, r18
    jal r0, ci_store
ci_op_1d:
    sgeu r16, r17, r18
    jal r0, ci_store
ci_op_1f:
    mulhu r16, r17, r18
    jal r0, ci_store
ci_op_53:
    fadd.s r16, r17, r18
    jal r0, ci_store
ci_op_54:
    fsub.s r16, r17, r18
    jal r0, ci_store
ci_op_55:
    fmul.s r16, r17, r18
    jal r0, ci_store
ci_op_56:
    fdiv.s r16, r17, r18
    jal r0, ci_store
ci_op_57:
    fsqrt.s r16, r17, r18
    jal r0, ci_store
ci_op_58:
    feq.s r16, r17, r18
    jal r0, ci_store
ci_op_59:
    flt.s r16, r17, r18
    jal r0, ci_store
ci_op_5a:
    fle.s r16, r17, r18
    jal r0, ci_store
ci_op_5b:
    fcvt.w.s r16, r17, r18
    jal r0, ci_store
ci_op_5c:
    fcvt.wu.s r16, r17, r18
    jal r0, ci_store
ci_op_5d:
    fcvt.s.w r16, r17, r18
    jal r0, ci_store
ci_op_5e:
    fcvt.s.wu r16, r17, r18
    jal r0, ci_store
ci_op_5f:
    fneg.s r16, r17, r18
    jal r0, ci_store
ci_op_60:
    fabs.s r16, r17, r18
    jal r0, ci_store
ci_op_10:
    jal r31, ci_imm_i
    add r16, r17, r15
    jal r0, ci_store
ci_op_11:
    jal r31, ci_imm_iu
    or r16, r17, r15
    jal r0, ci_store
ci_op_12:
    jal r31, ci_imm_iu
    and r16, r17, r15
    jal r0, ci_store
ci_op_13:
    jal r31, ci_imm_i
    sll r16, r17, r15
    jal r0, ci_store
ci_op_14:
    jal r31, ci_imm_i
    srl r16, r17, r15
    jal r0, ci_store
ci_op_15:
    jal r31, ci_imm_i
    sra r16, r17, r15
    jal r0, ci_store
ci_op_16:
    jal r31, ci_imm_i
    slt r16, r17, r15
    jal r0, ci_store
ci_op_17:
    jal r31, ci_imm_iu
    sltu r16, r17, r15
    jal r0, ci_store
ci_op_1e:
    jal r31, ci_imm_iu
    xor r16, r17, r15
    jal r0, ci_store
ci_op_20:
    lui r14, 0xFFFFF
    and r16, r22, r14
    jal r0, ci_store
ci_op_30:
    jal r31, ci_imm_i
    add r9, r17, r15
    ldb r16, r9, 0
    jal r0, ci_store
ci_op_31:
    jal r31, ci_imm_i
    add r9, r17, r15
    ldh r16, r9, 0
    jal r0, ci_store
ci_op_32:
    jal r31, ci_imm_i
    add r9, r17, r15
    ldw r16, r9, 0
    jal r0, ci_store
ci_op_33:
    jal r31, ci_imm_i
    add r9, r17, r15
    ldbu r16, r9, 0
    jal r0, ci_store
ci_op_34:
    jal r31, ci_imm_i
    add r9, r17, r15
    ldhu r16, r9, 0
    jal r0, ci_store
ci_op_38:
    jal r31, ci_imm_s
    add r9, r17, r15
    stb r9, r18, 0
    jal r0, ci_loop
ci_op_39:
    jal r31, ci_imm_s
    add r9, r17, r15
    sth r9, r18, 0
    jal r0, ci_loop
ci_op_3a:
    jal r31, ci_imm_s
    add r9, r17, r15
    stw r9, r18, 0
    jal r0, ci_loop
ci_op_3f:
    .word 0x0128803F     # assert_eq r17, r18
    jal r0, ci_loop
ci_op_48:
    beq r17, r18, ci_op_48_taken
    jal r0, ci_loop
ci_op_48_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_49:
    bne r17, r18, ci_op_49_taken
    jal r0, ci_loop
ci_op_49_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_4a:
    blt r17, r18, ci_op_4a_taken
    jal r0, ci_loop
ci_op_4a_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_4b:
    bge r17, r18, ci_op_4b_taken
    jal r0, ci_loop
ci_op_4b_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_4c:
    bltu r17, r18, ci_op_4c_taken
    jal r0, ci_loop
ci_op_4c_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_4d:
    bgeu r17, r18, ci_op_4d_taken
    jal r0, ci_loop
ci_op_4d_taken:
    jal r31, ci_imm_b
    add r24, r24, r15
    jal r0, ci_loop
ci_op_40:
    jal r31, ci_imm_j
    add r16, r24, r0
    addi r24, r24, -4
    add r24, r24, r15
    jal r0, ci_store
ci_op_41:
    jal r31, ci_imm_i
    add r9, r17, r15
    addi r10, r0, -2
    and r9, r9, r10
    add r16, r24, r0
    add r24, r9, r0
    jal r0, ci_store
ci_op_50:
    jal r0, ci_loop
ci_op_51:
    yield
    jal r0, ci_loop
ci_op_52:
    debug r17
    jal r0, ci_loop
ci_op_7f:
    ldw r1, r23, 4
    halt
ci_op_61:
    jal r31, ci_pair1
    jal r31, ci_pair2
    fadd.d r10, r12, r14
    jal r0, ci_store2
ci_op_62:
    jal r31, ci_pair1
    jal r31, ci_pair2
    fsub.d r10, r12, r14
    jal r0, ci_store2
ci_op_63:
    jal r31, ci_pair1
    jal r31, ci_pair2
    fmul.d r10, r12, r14
    jal r0, ci_store2
ci_op_64:
    jal r31, ci_pair1
    jal r31, ci_pair2
    fdiv.d r10, r12, r14
    jal r0, ci_store2
ci_op_65:
    jal r31, ci_pair1
    fsqrt.d r10, r12, r18
    jal r0, ci_store2
ci_op_66:
    jal r31, ci_pair1
    jal r31, ci_pair2
    feq.d r16, r12, r14
    jal r0, ci_store
ci_op_67:
    jal r31, ci_pair1
    jal r31, ci_pair2
    flt.d r16, r12, r14
    jal r0, ci_store
ci_op_68:
    jal r31, ci_pair1
    jal r31, ci_pair2
    fle.d r16, r12, r14
    jal r0, ci_store
ci_op_69:
    jal r31, ci_pair1
    fcvt.w.d r16, r12, r18
    jal r0, ci_store
ci_op_6a:
    jal r31, ci_pair1
    fcvt.wu.d r16, r12, r18
    jal r0, ci_store
ci_op_6b:
    fcvt.d.w r10, r17, r18
    jal r0, ci_store2
ci_op_6c:
    fcvt.d.wu r10, r17, r18
    jal r0, ci_store2
ci_op_6d:
    fcvt.d.s r10, r17, r18
    jal r0, ci_store2
ci_op_6e:
    jal r31, ci_pair1
    fcvt.s.d r16, r12, r18
    jal r0, ci_store
ci_op_6f:
    jal r31, ci_pair1
    fneg.d r10, r12, r18
    jal r0, ci_store2
ci_op_70:
    jal r31, ci_pair1
    fabs.d r10, r12, r18
    jal r0, ci_store2
ci_op_71:
    fcvt.l.s r10, r17, r18
    jal r0, ci_store2
ci_op_72:
    fcvt.lu.s r10, r17, r18
    jal r0, ci_store2
ci_op_73:
    jal r31, ci_pair1
    fcvt.s.l r16, r12, r18
    jal r0, ci_store
ci_op_74:
    jal r31, ci_pair1
    fcvt.s.lu r16, r12, r18
    jal r0, ci_store
ci_op_75:
    jal r31, ci_pair1
    fcvt.l.d r10, r12, r18
    jal r0, ci_store2
ci_op_76:
    jal r31, ci_pair1
    fcvt.lu.d r10, r12, r18
    jal r0, ci_store2
ci_op_77:
    jal r31, ci_pair1
    fcvt.d.l r10, r12, r18
    jal r0, ci_store2
ci_op_78:
    jal r31, ci_pair1
    fcvt.d.lu r10, r12, r18
    jal r0, ci_store2

# Word: (DOCODE) ( -- addr ) what a code word's xt holds (CODE sets it)
.text
    .align 2
head_docode_addr:
    .word head_fstrtod
    .byte 8
    .ascii "(DOCODE)"
    .align 2
    .word docode_addr_word
docode_addr_word:
    lui r1, %hi(docode)
    addi r1, r1, %lo(docode)
    addi r28, r28, -4
    stw r28, r1, 0
    jal r0, next

# Word: (;CODE) ( -- ) what ;CODE compiles: the word being defined is to
# run the machine code that follows this cell; then leave, as (DOES>) does
.text
    .align 2
head_semicode_rt:
    .word head_docode_addr
    .byte 7
    .ascii "(;CODE)"
    .align 2
    .word semicode_rt_word
semicode_rt_word:
    lui r1, %hi(var_compilation_wid)
    addi r1, r1, %lo(var_compilation_wid)
    ldw r1, r1, 0
    ldw r2, r1, 0
    ldbu r3, r2, 4
    addi r4, r0, 0x1F
    and r3, r3, r4
    addi r3, r3, 5
    add r3, r2, r3
    addi r3, r3, 3
    addi r4, r0, -4
    and r3, r3, r4
    lui r4, %hi(docode)
    addi r4, r4, %lo(docode)
    stw r3, r4, 0
    stw r3, r26, 4
    ldw r26, r27, 0
    addi r27, r27, 4
    jal r0, next

.data
    .align 2
ci_table:                      # a handler for each opcode
    .word ci_op_00, ci_op_01, ci_op_02, ci_op_03
    .word ci_op_04, ci_op_05, ci_op_06, ci_op_07
    .word ci_op_08, ci_op_09, ci_op_0a, ci_op_0b
    .word ci_op_0c, ci_op_0d, ci_op_0e, ci_op_0f
    .word ci_op_10, ci_op_11, ci_op_12, ci_op_13
    .word ci_op_14, ci_op_15, ci_op_16, ci_op_17
    .word ci_op_18, ci_op_19, ci_op_1a, ci_op_1b
    .word ci_op_1c, ci_op_1d, ci_op_1e, ci_op_1f
    .word ci_op_20, ci_illegal, ci_illegal, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_illegal
    .word ci_op_30, ci_op_31, ci_op_32, ci_op_33
    .word ci_op_34, ci_illegal, ci_illegal, ci_illegal
    .word ci_op_38, ci_op_39, ci_op_3a, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_op_3f
    .word ci_op_40, ci_op_41, ci_illegal, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_illegal
    .word ci_op_48, ci_op_49, ci_op_4a, ci_op_4b
    .word ci_op_4c, ci_op_4d, ci_illegal, ci_illegal
    .word ci_op_50, ci_op_51, ci_op_52, ci_op_53
    .word ci_op_54, ci_op_55, ci_op_56, ci_op_57
    .word ci_op_58, ci_op_59, ci_op_5a, ci_op_5b
    .word ci_op_5c, ci_op_5d, ci_op_5e, ci_op_5f
    .word ci_op_60, ci_op_61, ci_op_62, ci_op_63
    .word ci_op_64, ci_op_65, ci_op_66, ci_op_67
    .word ci_op_68, ci_op_69, ci_op_6a, ci_op_6b
    .word ci_op_6c, ci_op_6d, ci_op_6e, ci_op_6f
    .word ci_op_70, ci_op_71, ci_op_72, ci_op_73
    .word ci_op_74, ci_op_75, ci_op_76, ci_op_77
    .word ci_op_78, ci_illegal, ci_illegal, ci_illegal
    .word ci_illegal, ci_illegal, ci_illegal, ci_op_7f
.bss
    .align 2
ci_regs:        .space 136     # r0-r31, and a word past r31 for a pair
.text

# internal words of the boot thread
    .align 2
xt_banner:
    .word banner_word
xt_run_quit_hook:
    .word run_quit_hook_word

# the banner, when the input is a terminal
banner_word:
    lui r1, %hi(var_tty)
    addi r1, r1, %lo(var_tty)
    ldw r1, r1, 0
    beq r1, r0, banner_done
    lui r5, %hi(str_banner)
    addi r5, r5, %lo(str_banner)
    addi r4, r5, 14
banner_loop:
    bgeu r5, r4, banner_done
    ldbu r3, r5, 0
    debug r3
    addi r5, r5, 1
    jal r0, banner_loop
banner_done:
    jal r0, next

# QUIT-HOOK's xt, if one is set; it returns to the loop
run_quit_hook_word:
    lui r1, %hi(var_quit_hook)
    addi r1, r1, %lo(var_quit_hook)
    ldw r25, r1, 0
    beq r25, r0, banner_done
    ldw r24, r25, 0
    jalr r0, r24, 0

# ----------------------------------------------------------------------
# Variables
# ----------------------------------------------------------------------
.data
    .align 2
var_state:      .word 0
var_bye_hook:   .word 0
var_word_src:   .word 0            # where the interpreter's last name began in the source
var_base:       .word 10
var_here:       .word user_dictionary
var_latest:
    .word head_semicode_rt                 # Point to last defined word
var_to_in:      .word 0
var_wordlists:  .word 0            # (WORDLISTS): the last word list made
var_noname_last: .word 0           # nonzero: :NONAME made the newest definition
var_current_xt: .word 0            # the XT of the definition : or :NONAME began (RECURSE)
var_token:      .word 0            # where the last token WORD or (WORD) parsed starts in the input
var_locals:     .word 0            # LOCALS-LIST: the last local's header, 0 when none
var_blk:        .word 0            # BLK: the block being interpreted, 0 if none (7.6.1.0790)
var_exit_status: .word 0
var_tty:        .word 0            # the input is a terminal (isatty at start)
var_quit_hook:  .word 0            # xt run when QUIT, ABORT or an uncaught THROW returns to the input
var_throw_code: .word 0            # the code of that THROW (0 after QUIT)
var_source_id:  .word 0            # 0 = Console
var_source_ptr: .word tib
var_source_len: .word 0
var_prompt_enabled: .word 0        # 0 = suppress prompts (prelude), 1 = show prompts
var_leave_list:     .word 0        # compile-time leave-list head for DO...LOOP
var_hld:            .word 0            # Pictured numeric output pointer into pno_buf
var_catch_frame:    .word 0            # Exception frame pointer (0 = none)
var_compilation_wid: .word var_latest   # Current compilation wordlist (initially FORTH-WORDLIST)
var_cf_sp:          .word 0            # Control-flow validation stack depth (compile-time)
var_smudged:        .word 0            # Header ':' hid (length-byte bit 6) for ';' to reveal; 0 after :NONAME
var_number_hook:    .word 0            # xt the interpreter runs when NUMBER fails ( c-addr -- d 2 | n 1 | 0 ); prelude sets it
cache_epoch:        .word 1            # bumped by every new header; dates the cache's negative entries
var_found_header:   .word 0            # header FIND last matched; the interpreter reads its compile-only bit
                    .byte 0
    .align 2
search_order_count: .word 1            # Number of active search order entries
search_order:       .word var_latest   # Search order slot 0 (FORTH-WORDLIST)
                    .word 0            # Search order slot 1
                    .word 0            # Search order slot 2
                    .word 0            # Search order slot 3
                    .word 0            # Search order slot 4
                    .word 0            # Search order slot 5
                    .word 0            # Search order slot 6
                    .word 0            # Search order slot 7

    .align 2
interp_exec_thread:
    .word 0                  # Placeholder for XT
    .word interp_resume_xt

interp_saved_ip: .word 0     # Saved caller IP for interpreter dispatch
interp_resume_target: .word interpret_loop

interp_resume_xt:
    .word interpret_resume

# Zero-filled buffers go in .bss to avoid bloating the binary
.bss
    .align 2
tib:            .space 4096        # Terminal Input Buffer: a line of the user input device
user_dictionary: .space 2097152    # 2MB space for new words
user_dictionary_end:
word_buf:       .space 256         # (WORD) / : / CREATE counted-name buffer (len+name): the interpreter's
throw_name:     .space 256         # (THROW-NAME): the name of the last -13 or -14
word_buf_std:   .space 256         # the standard WORD's own counted-string buffer
pno_buf:        .space 128         # Pictured numeric output + '.' conversion
file_path_buf:   .space 512        # Temporary path buffer
file_path_buf2:  .space 512        # Secondary path buffer (rename)
file_stat_buf:   .space 128        # struct stat scratch buffer
squote_ibuf0:    .space 256        # S" interpret-mode transient buffer 0
squote_ibuf1:    .space 256        # S" interpret-mode transient buffer 1
squote_ibuf2:    .space 256        # S" interpret-mode transient buffer 2
squote_ibuf3:    .space 256        # S" interpret-mode transient buffer 3
squote_iwhich:   .space 4          # Toggle: which transient buffer to use next
cf_stack:        .space 1024       # Control-flow validation stack (one tag byte per open construct)
    .align 2
dict_cache:      .space 16384      # 1024 x {hash, wid, header, epoch}: the dictionary lookup cache


# ----------------------------------------------------------------------
# Boot Program
# ----------------------------------------------------------------------
.data
str_prompt:
    .ascii "ok> "
str_banner:
    .ascii "SLOW-32 Forth\n"

.text
cold_start_body:
    # Initialize BASE to 10
    .word xt_lit
    .word 10
    .word xt_base
    .word xt_store

    .word xt_banner

    # QUIT and an uncaught THROW come in here: the hook, then the loop
quit_entry:
    .word xt_run_quit_hook
cold_loop:
    # Conditional prompt: check var_prompt_enabled
    .word xt_lit
    .word var_prompt_enabled
    .word xt_fetch
    .word xt_0branch
    .word 20
.Lcp1:
    .word xt_lit
    .word str_prompt
    .word xt_lit
    .word 4
    .word xt_type

cold_after_prompt:
    .word xt_tib       # TIB address
    .word xt_lit
    .word 4096 # Max length
    .word xt_accept    # Returns count (-1 = EOF)

    # Check EOF: count == -1?
    .word xt_dup
    .word xt_lit
    .word -1
    .word xt_equals
    .word xt_0branch
    .word 8
.Lcp2:
    .word xt_drop
    .word xt_bye  # EOF: exit

.Lcp3:
    # Check blank line: count == 0?
    .word xt_dup
    .word xt_zero_equal
    .word xt_0branch
    .word 12
.Lcp4:
    .word xt_drop
    .word xt_branch
    .word -116
.Lcp5:

.Lcp6:
    # Normal line: interpret
    .word xt_num_tib   # #TIB address
    .word xt_store     # #TIB !
    .word xt_lit
    .word 0
    .word xt_to_in
    .word xt_store     # >IN !
    .word xt_interpret
    .word xt_branch
    .word -152
.Lcp7:

