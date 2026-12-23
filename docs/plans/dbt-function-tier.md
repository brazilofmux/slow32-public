# What the DBT could take from the lifter

Drafted 2026-12-21, after a round with `tools/lifter`. The lifter
translates a whole `.s32x` to LLVM IR, then Homebrew's `opt -O2` and
`llc -O2` build a native arm64 program from it. Each program is measured
three ways (slow32-dbt, lifted, and the C source built natively) with
the outputs held equal. The profile is the oracle.

The one-line version: **on Lua the lifter is three times faster than
the DBT. Almost none of that comes from instruction selection. It
comes from what the lifter treats as one unit (a function), and from
the contract between units (the calling convention).** The DBT works
in blocks and has no such contract. So the improvement would be a new
tier, not a better block.

## The measurements

Lua 5.4 running a mix: fib(30), a sort of a million elements, and
200,000 `string.format` and `gmatch` calls. Both sides are built with
`LUA_32BITS`. SLOW-32's `long` is 32 bits and the host's is 64, so
without it the two builds run different programs. The run is
7.17 billion guest instructions.

All times are best of 5, taken with other work running on the
machine. Ratios within one run are the trustworthy part.

| | time | vs native |
|---|---|---|
| native arm64 | 0.27 s | 1.00 |
| slow32-dbt | 1.15 s | 4.2 |
| slow32-dbt `-U` (no bounds or W^X checks) | 1.11 s | 4.1 |
| slow32-dbt `-I` (no native stubs or hooks) | 1.15 s | 4.2 |
| lifted, every call through the register file | 1.79 s | 6.6 |
| lifted, `-abi` | 0.56 s | 2.1 |
| lifted, `-abi`, functions with signatures | 0.39 s | 1.45 |
| the same with select raising off (`-no-raise`) | 0.39 s | 1.46 |

On benchmark_core (the 100M-iteration build) the lifted program runs
at native speed, 0.23 s, against the DBT's 0.43 s. Its branch kernel
alone: DBT 3.0x native, lifted 0.97x.

## What the gap is not

- **Memory checks.** Turning off every bounds and W^X check (`-U`)
  saves 3%. The lifted program makes no such checks, but that is not
  where the gap is.
- **Native stubs and hooks.** `-I` changes nothing on this workload.
- **The select idiom, on Lua.** SLOW-32 clang writes `c ? T : F`
  without a branch, as `F ^ ((T ^ F) & -c)`. The lifter turns that back
  into a select (about 2,200 sites in this binary), but on Lua the
  lifted program runs just as fast without that step. Once every value
  has a name of its own, LLVM finds the idiom by itself.

## What it is

The plain lifter is slower than the DBT (1.79 s). It writes the whole
guest register file to memory at every call and reads it back after.
`-abi` lets it trust the convention that SLOW-32 clang and stage08 cc
both follow:

- arguments in r3-r10 and sp;
- results in r1-r2;
- r11-r28 and r30 are preserved by the callee;
- r31 is clobbered by a call.

Under that contract, three things happen, and all three depend on the
function being the unit:

1. **A call passes only what the convention passes.** Each lifted
   function keeps its registers in its own frame, so a callee cannot
   disturb its caller's registers. Nothing else needs to be written
   back at a call.
2. **The prologue's saves of callee-saved registers disappear.** A
   store of an incoming r11-r28 or r30 to the stack, before the
   function has written that register, saves a value that only the
   epilogue will read. In the lifted program, the caller's copy of
   that register lives in the caller's frame anyway. Each save the
   compiler emitted, and its matching restore, would have cost a load
   and a store per call. They go away, and so do their memory checks.
3. **Registers are allocated across the whole function.** The function
   takes r3-r8 and sp as host arguments and returns r1-r2 as a host
   pair. LLVM keeps values in host registers across loops and calls,
   and inlines small functions into their callers. With at most eight
   parameters, a guest tail call stays a host jump.

The DBT can't take any of the three directly. It has one register file,
in `dbt_cpu_state_t`. Its unit is a block or superblock that ends at
every JAL and JALR. Its register cache (seven host registers on arm64,
chosen per block by use count) is loaded at block entry and flushed at
block exit. The epilogue's restore is what gives the caller its
callee-saved registers back, so the DBT can't drop the save. And with
no function in view, it can't allocate across a call or a loop that
crosses one.

That fits the June 2026 finding that "Stage 5 buys nothing" on
benchmark_core: that program's hot loop is one block with no calls.
On Lua, where most of the work is calls, the same comparison leaves a
factor of three.

## What the DBT could take

### 1. Select fusion that follows values, not register names

This is local and small, and it is measurable on its own.

The DBT already fuses the idiom (`select_idiom_scan`, the arm64 and
x86-64 twins). On this Lua run it fused **3 times**. Here is what
produces the `-c` masks in the binary:

| where the boolean comes from | sites |
|---|---|
| a register compare in the same block (`seq`, `sltu`, `sgtu`, `sgt`, `slt`, `sne`) | 693 |
| another block | 107 |
| something else (loads, arithmetic, floating-point compares) | about 90 |

Most are in reach, but the scan rejects them. It requires that no
operand be overwritten between the compare and the final XOR. clang's
register allocator overwrites operands constantly:

```
sltu  r1, r1, r6        ; the boolean replaces its own operand
sub   r1, zero, r1
and   r1, r5, r1
xor   r4, r4, r1
```

```
seq   r4, r3, r4        ; the same, the other side
slli  r3, r3, 3
addi  r3, r3, 20
sub   r4, zero, r4
xori  r5, r3, 16        ; T ^ F is a constant: T = F ^ 16
and   r4, r5, r4
xor   r3, r3, r4
```

The lifter keeps facts about values instead (this is a boolean, this
is its mask, this is T ^ F), so it never needs a register to survive.
The DBT could do the same while it translates. When it sees the mask,
it would keep the boolean in a scratch host register and emit
`AND u, D, M` as `CSEL u, D, wzr, cond`, where D is T ^ F. Then the
chain to the select's result is a compare, a CSEL and an EOR, whether
or not anything was overwritten.

The target is the branch kernel (DBT 3.0x against lifted 0.97x), not
Lua. isafuzz, both differentials and `--paranoid-lite` are the gates,
as for any change to the translator.

### 2. A function tier, gated by a shape check

This is the large item, and it is what the goal set for Stage 5
points to: bringing `opt` in house.

A hot function would be translated whole, with the calling convention
as its contract. Its registers would live in host registers and a host
frame. It would be entered from blocks and would leave to blocks
through one gate, which writes the register file back. In the lifter
that gate is `s32_dispatch`. Everything that doesn't qualify stays
with the block translator, which keeps its full generality.

The shape check plays the part that `cobol/` gives its own decision
about what the stage08 backend may take and what must stay COBOL. Not
every function keeps the convention, and the DBT must stay correct
for every program. A function qualifies when its machine code shows:

- **sp moves only by constants.** It comes back to its entry value at
  every return, and every return is `jalr r0, r31, 0`.
- **Callee-saved registers are saved before they are written,** to
  sp-relative slots, and restored before each return.
- **Indirect jumps are table jumps within the function.** The lifter
  finds the tables as data words that point into a function holding a
  `jalr r0`.
- **Calls and their results follow the convention:** at most r3-r8 and
  sp as values; r9, r10 and stack arguments through memory, as the
  lifter does now.
- **setjmp and longjmp are recognized by name** and lowered as the
  lifter lowers them: the host's `_setjmp` in the calling frame, the
  saved registers kept per guest buffer.

Two kinds of program break the contract on purpose:

- **A program that can unwind** (one that links the C++ ABI). Its
  unwinder reads callee-saved registers back from the stack slots, so
  in such a program the saves must stay. In the lifter the six C++
  tests fail with and without `-abi`, so the lifter hasn't tested this
  point yet.
- **Hand-written assembly.** It is checked like anything else, and
  usually fails the check.

### 3. Where the optimizer comes from

There are three places it could come from, and they can be tried in
this order:

- **The lifter ahead of time**, as now. It is already an
  experiment-grade AOT path: 132 of the 151 regression tests, and all
  eleven of Lua's own tests, give the same output as the reference
  interpreter. That makes it the oracle for everything below. For any
  function, LLVM's result is the number to measure against, one
  function at a time, by profile.
- **LLVM at run time** (ORC). This is the shortest road to the tier,
  and the one that would need the least new code. But it adds the
  largest dependency the engines have ever had, and that runs against
  "in house".
- **An in-house optimizer.** There is code for this already: stage 5
  in `tools/dbt` (SSA, register allocation, BURG) and the clean-room
  `tools/dbt5`, both parked. Neither got far enough to show a win.
  Both stopped before they had a workload that showed headroom. They
  have one now. The lifter's IR is the specification of what their
  input should look like, and LLVM's output is the bar.

## Measured, 2026-12-21

Item 1 landed: the select fusion now follows values (DBT-34).
benchmark_core's branch kernel went from 0.297 s to 0.212 s on arm64,
and Lua is unchanged, as expected above.  For item 2, the same Lua run:

**The shape check, run statically over the binary and weighted by the
reference interpreter's per-address counts (`slow32 -p`).**  Of 1,344
functions, 1,338 pass.  They hold 100.0% of the 7.17 billion
instructions executed; 53 of them pass through table jumps.  The six
that fail:

- `longjmp`, as expected;
- `memcpy`, `memset` and `memswap` in assembly;
- the GC's `correctgraylist`, which jumps through a table with `jalr
  zero, lr, 0`.  That is the return instruction, with lr loaded from the
  table; the lifter took it for a return (fixed, 6e60130d).  So a
  return is a `jalr r0, lr, 0` with lr holding its entry value, not the
  instruction alone;
- and, before d8fe5d71, the runtime's `llvm.smax.i32` and three
  siblings, which clobbered r11.  The check found a convention break
  that no gate had seen.

The check is `tools/lifter/shape.py`, about 200 lines of Python over the
disassembly: an
abstract interpretation tracking sp and fp as offsets from entry, and
for each callee-saved register whether it still holds its entry value
and which slot holds a copy.  It is the analysis the tier's gate needs.

**What the tier removes from the guest's own work.**

| guest instructions | count | share |
|---|---|---|
| saves of callee-saved registers | 663 M | 9.2% |
| their restores | 663 M | 9.2% |
| calls | 137 M | 1.9% |
| returns | 137 M | 1.9% |
| tail calls | 54 M | 0.8% |
| other frame loads and stores | 23 M | 0.3% |

A fifth of what Lua executes is the calling convention keeping its
promise through memory.  In the tier those are registers in a host
frame, or nothing.

**How the DBT's time divides.**  Counted on the host for the same run
(`/usr/bin/time -l`):

| | host instructions | per guest instr | cycles |
|---|---|---|---|
| native | 6.5 G | -- | 1.25 G |
| DBT | 41.8 G | 5.8 | 5.00 G |
| DBT, no bounds or W^X checks (`-U`) | 28.6 G | 4.0 | 4.82 G |
| DBT, no register cache (`-R`) | 39.4 G | 5.5 | 6.45 G |
| DBT, no superblocks (`-S`) | 45.3 G | 6.3 | 5.48 G |
| lifted, `-abi` | 12.7 G | 1.8 | 1.78 G |

The checks are a third of the DBT's instructions and 3.5% of its
cycles: they retire beside the work (the DBT runs at 8.4 instructions
a cycle).  So the gap is latency.  The values travel through memory: a
guest register crossing a block boundary is stored and reloaded, and
each save and restore is a store and a reload.  Turning the register
cache off, so that every value makes that trip, costs 29% more cycles.
That is the one mechanism the tier extends from a block to a whole
function, across calls.

**SQLite, the second workload.**  The shell built at -O2, to match Lua,
running an in-memory script: 200,000 rows inserted and indexed, then
grouping, a self-join, LIKE, an update, a delete, sorting and an
integrity check.  It executes 8.10 billion guest instructions.

Of 2,501 functions, 2,499 pass, and they hold 100.0% of the run.  The
two that fail:

- `sqlite3RunParser`, which moves sp by a variable amount;
- `freeP4`, which pops its frame and tail-calls through a function
  pointer.  The check takes every indirect jump for a table jump, so
  this verdict is too strict.  A real gate would read the jump tables
  from the data, as the lifter does.

Frames past an immediate's reach save through a register holding
sp + 2047; the check follows any register known to hold sp plus a
constant.

| guest instructions | Lua | SQLite |
|---|---|---|
| saves and restores of callee-saved registers | 18.4% | 11.0% |
| calls, returns, tail calls | 4.6% | 2.4% |
| other frame loads and stores | 0.3% | 1.9% |

| | host instructions | cycles | vs native |
|---|---|---|---|
| native | 5.4 G | 1.19 G | |
| DBT | 40.4 G | 5.25 G | 4.4x |
| DBT, `-U` | 29.8 G | 4.73 G | 4.0x |
| DBT, `-R` | 40.2 G | 6.81 G | 5.7x |
| DBT, `-S` | 43.1 G | 5.38 G | 4.5x |
| lifted, `-abi` | 18.3 G | 2.48 G | 2.1x |

The shape is Lua's.  The DBT is 4.4x native at IPC 7.7, the checks
are 10% of its cycles here, and without the register cache it takes 30%
more.  Calls are rarer than in Lua, and saves and restores a smaller
share, so the tier's direct saving is smaller on SQLite.  What it
keeps from the register cache, values held in registers across a whole
function rather than a block, is the larger part on both.

The lifted build is further from native here (2.1x against Lua's
1.45x), and most of that is not the code's shape.  `memcpy` is 12.8%
of SQLite's guest instructions, and 64-bit division and remainder
(`__udivdi3`, `__moddi3`; varints and page arithmetic) another 5.7%.
The DBT hooks both to native code; the lifter lifts the guest's own.
A function tier would keep the hooks.

## A prototype, 2026-12-21: the oracle behind the hook gate

To measure the tier before building one, LLVM stood in for its
optimizer.  Five of Lua's hot functions run their lifted code, `s32-lift
-abi` then `opt -O2`, inside the DBT: `lua_geti`, `lua_compare` (with
`luaV_lessthan`, which it reaches by a tail call), `lua_seti`,
`lua_type` and `lua_settop`.  Together they are about 47% of the guest
instructions, and none calls out on the bench.  `singlematch` would
have been a sixth, but it is static, and the hook lookup sees only
global symbols.

The gate is the hook stub: a hook at each function's entry calls a
wrapper with the register file and guest memory.  The wrapper takes
r3-r8 and sp, runs the lifted function and leaves r1 and r2.  A call
out of a tiered function runs the callee nested in the DBT, with lr set
to a sentinel, one per depth, until the callee returns to it.  A guest
`longjmp` past a tiered frame shows as a return to an outer sentinel,
and the host unwinds to that level.  The first version was scratch,
with Lua's addresses written into it; the tool it became is below.

| Lua bench, arm64 | cycles | time |
|---|---|---|
| DBT | 4.83 G | 1.155 s |
| DBT with the five tiered | 3.65 G | 0.889 s |
| lifted, whole program | 1.78 G | 0.401 s |

1.30x from five functions.  The first gate went through
`dbt_hook_call` and two more calls, and gave half that: 4.25 G cycles.
With it, `lua_type` and `lua_settop` (15 and 18 guest instructions a
call) came out slower or even.  With the stub calling the wrapper
directly, and the lifted body inlined into it, every one pays:

| function | guest instructions a call | cycles saved a call |
|---|---|---|
| `lua_compare` | 57 | 23 |
| `lua_geti` | 45 | 17 |
| `lua_seti` | 46 | 19 |
| `lua_settop` | 18 | 5.5 |
| `lua_type` | 15 | 2.9 |

The gate's cost decides which functions are worth tiering, so the gate
has to be cheap.  Here it is still a block exit in the caller, which
flushes the register cache before the call and reloads it after.

Correctness: Lua's eleven tests print with the tier what they print
without, three of them through call-outs.  A test of errors raised in
metamethods that tiered functions call out to, caught by a `pcall`
outside, between or beyond the tiered frames, prints what native Lua
prints; three of its errors unwind host frames.  An error that unwinds
past every tiered frame used to leave the program inside the nested loop
with its host frames never released; `longjmp` is a hook since
2026-12-22 (below).

What the prototype says for the tier itself:

- **The unit is right.**  Five functions, with the rest of the program
  left to the blocks, give a third off.
- **The gate is the cost to beat.**  It should be a direct call, from
  translated code that keeps the arguments in registers.
- **Call-outs work as nested runs,** which makes "tier whatever passes
  the shape check" possible without tiering the whole call graph.
- **The optimizer is next.**  LLVM did the work here.  An in-house
  translator of a whole function, with the register cache spanning the
  function and the saves and restores dropped, is what to measure
  against this.

## The tool: `tools/lifter/tier.py` and `S32_TIER`

The prototype, made general so it is not lost and not Lua's alone.
`tier.py PROG.s32x -o LIB FUNC...` builds a tier library for any
program.  `--profile PROF --top N` lets it choose: the N hottest
functions that pass the shape check, leaving out the routines the DBT
already runs natively.  `S32_TIER=LIB slow32-dbt PROG.s32x` runs the
program with it.  The pieces:

- **The library** (`tier.h`) holds, for each function, its guest address,
  its entry and its name.  Entries go by address, so static functions
  can be tiered too.  It also holds an FNV-1a hash of the code region,
  and the DBT refuses the library for any other program.
- **Calls out, and indirect calls,** go back to the DBT through a pointer
  the DBT sets at load (`dbt_tier_callout`).  A call to a function that
  is itself tiered enters through that function's own stub.
- **What a library may not hold:** a function whose lifted code needs
  `setjmp`, or the `yield`, `debug` and `halt` the DBT services.
  tier.py leaves such a function out and says so.
- **Where it runs:** arm64 with `dlopen` (`DBT_TIER`).  The DBTs the cross
  compilers build compile it out, and a DBT without it refuses
  `S32_TIER`, as do paranoid and two-pass modes.
- **Its gate,** `tools/lifter/tier-test.sh`, builds a library of nine Lua
  functions for `lua/lua.s32x`.  Lua's tests and `tier-unwind.lua` must
  print the same with it and without it, and a library offered to the
  wrong program must be refused.  Lua's own `pcall` and coroutine tests
  unwind through it.

| arm64 | DBT | tier | lifted |
|---|---|---|---|
| Lua, the five functions above | 1.145 s | 0.893 s | 0.401 s |
| Lua, `--profile --top 24` | 1.178 s | 0.577 s | |
| SQLite, `--profile --top 16` | 1.260 s | 1.092 s | 0.596 s |
| SQLite, `--profile --top 64` | 1.260 s | 0.742 s | |
| SQLite, `--profile --top 128` | 1.260 s | 0.771 s | |

Three things made the call outs cheap enough to pay:

- **`_setjmp`, not `setjmp`.**  macOS's `setjmp` saves the signal mask,
  a system call on every call out.  With it, Lua's first profile-chosen
  library ran *slower* than the DBT, 1.84 s.
- **Direct calls within the library.**  SQLite reaches its comparators
  through pointers.  The library's dispatch now calls a target it holds
  directly, instead of going out to the DBT and back in through the
  stub.
- **Native routines without a nested run.**  A call out to `memcpy`,
  `memmove`, `memset` or `memcmp`, when the DBT runs that routine
  natively, is done in `dbt_tier_callout` itself.  It makes the stub's
  range checks, in C, and on any range the stub would fault on it falls
  back to the nested run, where the stub faults as before.  A hook is
  called as its stub calls it.  At 64 functions, 19.5 of SQLite's 24
  million calls out go this way.

**A wrong-code bug found on the way, now fixed:** the lifted code holds
guest memory as a `noalias` pointer.  A call out that was not handed it
was, to LLVM, a call that leaves guest memory alone.  In
`sqlite3BtreeNext` it hoisted a loop's loads past the call to
`moveToChild`, and SQLite reported its database malformed.  Lua's tests
never reached such a loop, so the 0.629 s first measured for Lua came
from a library built with the bug.  Every call out now takes guest
memory as its first argument, and the descriptor went to version 2, so
the DBT refuses libraries built the old way.  `tier-test.sh` has an
SQLite leg that fails with the fix undone.

What a library takes is now the open question.  A bigger one is not
always better.  SQLite at 128 functions is slower than at 64, and Lua's
`luaV_execute`, tiered, makes many calls out.  Each call out still costs
a nested run, a dispatcher lookup and a block exit in the caller.

Still open: where the lifted program's remaining gap goes, function by
function.

## Step 2: the DBT translates whole functions itself (`S32_FTIER`)

`tools/dbt/ftier.c`, with `ftier_a64.c` (arm64 only), translates whole functions with no
LLVM.  `S32_FTIER=name,...`, an address, or `all` (`all:A-B` for
bisecting by function) turns it on.  The shape check is the one in
`tools/lifter/shape.py`.  On top of it the tier does four things:

- It allocates host registers over the whole function: registers live
  across calls go to callee-saved host registers, and the rest are
  spilled to a frame.
- It drops the saves of callee-saved registers that nothing but their
  restores reads; a restore reads the register file instead.
- It checks the frame's extent once, before the first frame access on
  each path, against the W^X limit, the top of memory and the guard
  below the stack.  Other accesses are checked one at a time.
- It turns table jumps into host tables.

A function goes back to the blocks partway (it returns the guest pc
where they go on) when a check would fail somewhere the blocks must
fault at their own instruction, and at a tail call, so that a million
tail calls take no host stack.

Its gate is `tools/dbt/ftier-test.sh`, every function it takes against
the DBT without it: Lua's tests, SQLite, the clang regression suite and
the stage08 kit corpus.  The two suites found three defects in their
first runs:

- **Dropped saves moved a stack overflow's fault.**  The DBT's guard
  below the stack faults at the first store that reaches it, and with
  saves dropped that was a different store.  The frame check now covers
  dropped accesses too, and treats the guard as out of range.
- **A call to a function that does not keep the calling convention.**
  The kit's `__moddi3` calls its division helper, which answers in r11
  and r12.  The tier had assumed callee-saved registers come back
  unchanged.  A direct call now counts as conforming only when the
  shape check passes on its callee.  Any other call, including every
  call through a pointer, is made exactly: every register that differs
  goes to the register file, and every register is read back
  afterwards.  The entry values the function must restore are kept in
  its frame.
- **Programs that unwind.**  The C++ unwinder reads callee-saved
  registers from the register file, where this tier never puts them.
  A program with `__cxa_throw` or `_Unwind_RaiseException` gets no
  functions at all.

A call from one translated function to another is a host `bl`.  If the
callee goes back to the blocks partway, the rest runs at a nested level
whose sentinel the caller has already put in lr.

**Measured** (M5 Max, best of 5, `bench.lua` and the SQLite benchmark of
the sections above):

| | Lua | SQLite |
|---|---|---|
| plain DBT | 1.150 s | 1.249 s |
| `S32_FTIER=all`, calls out through the DBT | 2.834 s | 1.691 s |
| `S32_FTIER=all`, direct calls | 1.186 s | 1.400 s |
| LLVM tier (top 24 / top 64) | 0.574 s | 0.755 s |

Function by function on Lua, one function at a time, the code is level
with LLVM's.  For example, `lua_geti` runs in 1.094 s against LLVM's
1.075 s, and `luaH_getint` in 1.172 s against 1.173 s.  Taken all
together it is not yet ahead of the plain DBT.  The functions that
matter most are the ones it refuses: 216 of Lua's for floating point,
`luaV_execute` among them, so Lua's interpreter loop stays in the
blocks.  Each entry to a translated function from the blocks goes
through a hook stub.

Next: floating point, then compare-and-branch fusion.  After that,
measure again, function by function, against the LLVM tier.

### Round 2 of step 2: floating point, guarded memory, calls through pointers

- **Floating point:** the tier now takes floating point, with the host
  instructions the blocks use and doubles in register pairs, so
  `luaV_execute` is in.  Only 2 of Lua's functions are refused for an
  instruction now, against 216 before.
- **One table per function:** all of a function's table jumps now share
  one table.  Each `luaV_execute` dispatch had carried its own copy of a
  3,434-entry table, and the function came to 466 KB of host code.
- **Guarded memory:** with `S32_FTIER` set, guest memory is reserved to
  4 GB past mem_base.  Loads go unchecked, and stores are checked only
  against the W^X limit.  An access past the top faults on the
  reservation, and the signal handler finds the guest pc and the address
  in a map of every access the tier emitted.  The fault line is the
  DBT's own, a straddling word included (`tests/ftier-fault.c`, a leg
  of the gate).  The LLVM tier does no checks at all, and the remaining
  difference was there: Lua went from 33.5G host instructions to 29.8G.
- **Calls through pointers:** an indirect call now finds a function of
  the tier in a table by guest pc and branches straight into it.  Before,
  each one went out through the DBT, with a hook lookup and a `_setjmp`.
  SQLite reaches its comparators and pager methods that way, about 12
  million calls on the benchmark.  This round's bug was here: a branch
  patched at the wrong offset left a `b.ne` to itself, taken when a
  stray register had a low bit set.  It hung `tier-unwind.lua` about
  half the time, and the gate passed it once.  Every gate run now has a
  time limit.

| | Lua | SQLite |
|---|---|---|
| plain DBT | 1.169 s | 1.265 s |
| `S32_FTIER=all` | 1.107 s | 1.048 s |
| LLVM tier (top 24 / top 64) | 0.574 s | 0.755 s |

The tier is now ahead of the plain DBT on both workloads, by 5% on Lua
and 17% on SQLite.  LLVM is still about twice as fast on Lua.  The rest
of that gap is in the code itself: 12 of `luaV_execute`'s registers are
spilled, and compares and branches are not fused.

### Round 3 of step 2: allocation, tail calls, frames, compare-and-branch

- **Tail calls:** a tail call to a function of the tier is now a host
  branch taken after the epilogue, so the callee returns to this
  function's caller.  Through a pointer, the callee is found in the
  entry table.  Before, a tail call returned the callee's address and
  the caller ran the callee at a nested level, with a `_setjmp`, through
  the blocks and its hook stub.  Lua's sort comparisons tail-call, 22
  million times on `sort.lua`.  This was the largest gain of the round.
- **Allocation:** uses count eight times for each loop they are in.  A
  register live across a call may now take a caller-saved host register,
  kept in the frame around the calls it lives across.  Before, it had
  only the eight callee-saved registers or the stack.
- **Prologue and epilogue:** a function saves only the callee-saved host
  registers it uses.
- **Frame check:** it tests, in line, that the frame lies in the stack
  region above the guard, with short immediates.  The full check runs
  out of line, for a frame anywhere else.
- **Compare and branch:** a set instruction whose only use is the branch
  after it becomes one compare and branch.  Clang's code rarely has the
  pair (21 in Lua); stage08's has it often (1,773 in `cc.s32x`).
- **A latent defect, fixed:** when a callee reached by a direct call
  went back to the blocks partway, the nested level overwrote guest lr
  with its sentinel.  That would have lost a value of lr the callee had
  written and still needed.  `tier_nest` takes a `rest` flag for this case.

| | Lua | SQLite | stage08 cc on sqlite3.c |
|---|---|---|---|
| plain DBT | 1.149 s | 1.233 s | 26.8 s |
| `S32_FTIER=all` | 0.712 s | 0.937 s | 7.9 s |
| LLVM tier (top 24 / top 64) | 0.574 s | 0.755 s | |

The kit's compiler, built by stage08, is 3.4 times faster with the tier,
and its 5.5 MB of output is byte for byte the same.

By phase on Lua, `fib` is level with LLVM (0.137 s against 0.142 s), and
string formatting and `gmatch` are close.  `table.sort` is 0.461 s against
LLVM's 0.284 s.  What remains there is the cost of each call between
functions of the tier: the arguments and results pass through the
register file in memory, plus the sentinel and the prologue.

### Round 4 of step 2: arguments in registers

- **Two entries for each function.**  Calls from other functions of the
  tier go to the register entry: r3-r10 in w0-w7, sp in w8, and r1 and
  r2 back in w1 and w2, with w0 still 0 or the pc where the blocks go
  on.  The memory entry, `fn(cr, mem)`, wraps it for the hook stub and
  for calls through pointers.  It loads the arguments from cr and puts
  r1, r2 and sp back afterwards.  x20 and x21 (cr and memory) are the
  same in every function, so only the memory entry sets and saves them.
- **Only the arguments a callee reads.**  The loader analyses each
  function once and keeps it.  Then it finds the arguments each register
  entry takes, starting from none and growing them until every
  function's are what it reads, given its callees'.  A worklist revisits
  only the callers of a function whose arguments grew.  This settles
  mutual recursion at what is read, not at all eight.  `plan` is in
  three parts, so that the rounds redo only uses and liveness.  Loading
  SQLite's 2,600 functions takes 0.129 s, against 0.136 s before.
- **sp after a direct call** comes from the frame slot that was already
  kept for a callee that goes back to the blocks.  A callee may leave its
  own sp in cr, and the caller had read sp from there when it was clean.
  That was the first defect this round found; a stack fault in SQLite's
  sorter showed it.
- **lr for a call** is one load from `cpu->tier_lr`, which the DBT keeps
  current with its level, instead of a computation from `tier_depth`.

| | before | arguments in registers | LLVM tier |
|---|---|---|---|
| Lua | 0.713 s | 0.566 s | 0.574 s |
| SQLite | 0.934 s | 0.897 s | 0.755 s |
| `table.sort` (sort4.lua) | 1.924 s | 1.450 s | |

On the whole Lua benchmark the DBT's own tier is now as fast as the LLVM
tier.

### Round 5 of step 2: calls through pointers, and SQLite against LLVM

- **A call through a pointer** to a function of the tier goes to its
  register entry, as a direct call does.  ft_entries holds register
  entries now.  The call is split in two: to the tier with the arguments
  in registers and callee-saved registers left where they are, or out
  through the DBT as an exact call.  An indirect tail call to the tier
  branches to the register entry too.
- **Thunks.**  SQLite reaches memcpy and its kind through
  `lui/addi/jalr r0` sequences.  A call out follows up to four of them
  before it looks for a native routine or a hook, so these calls no
  longer go through the cache: 3.49 million lookups became 30,000.
- **DBT-36, a wrong answer since round 4.**  A function that reads some
  of its arguments and jumps through a pointer passed the others on
  unread.  They were in neither cr nor a register.  Now the arguments
  and sp count as used at every exit to code the tier cannot follow.
  Test: regression/tests/feature-args-passed-on.  ftier-test.sh now runs
  `tools/dbt/tests/ftier-calls.lua` too.  That leg failed on this round's
  first draft, which lost sp across a call through a pointer.

| | round 4 | round 5 | LLVM tier |
|---|---|---|---|
| Lua | 0.566 s | 0.569 s | 0.568 s |
| SQLite | 0.897 s | 0.794 s | 0.612 s (top 256), 0.677 s (top 64) |

The SQLite figure for the LLVM tier in the tables above (0.755 s) came
from a library older than its program.  With the library rebuilt, the
gap is the 0.18 s here.  Both tiers make the same 23 million calls out,
nearly all to native code, so the calls out are not the difference.
Profiles of whole runs put most of the gap in a few functions.  In
`sqlite3BtreeIndexMoveto` the tier spent 39 samples to LLVM's 11.  Its
hot path is a call through a pointer (the comparison), which before the
split stored most of the function's registers to cr and loaded them back;
that profile is to be taken again.
`sqlite3_str_vappendf` spends 24 samples to 8.  LLVM also inlines the
sorter's helpers into `vdbeSorterSort` and the pager's into their callers.
The next levers are which registers live values stay in across calls,
and inlining small callees.

### Round 6 of step 2: registers, and where the time goes

A new profile after round 5 put `sqlite3BtreeIndexMoveto` at about 8
samples, down from 39.  The split call through a pointer had done what
this round meant to do there.  Two other changes followed.

- **Arguments stay where they arrive.**  The allocator gives r4-r10 the
  host registers they come in (x1-x7) when those are free, and r1 and r2
  the ones they return in.  The pool used to hand out x9-x15 first, so
  a small function began by moving its arguments: `vdbeRecordCompareInt`
  moved nine and now moves three.
- **Calls through the linker's stubs.**  A call to a `lui/addi/jalr r0`
  stub was made exactly, every register stored to cr before it and
  loaded after.  The stub's own shape doesn't keep the convention.
  SQLite's digit loop in `sqlite3_str_vappendf` stored and loaded thirty
  registers for each digit around its call to `__udivdi3`.  `conforming`
  now follows the stub, as `tier_call` does at run time.  A hooked routine
  keeps the convention by its hook's contract, and memcpy, memmove,
  memset and memcmp by the DBT's native routines.

| SQLite | instructions | cycles | time |
|---|---|---|---|
| round 5 | 20.35 G | 3.35 G | 0.78 s |
| arguments where they arrive | 19.81 G | 3.37 G | 0.78 s |
| and stubs followed | 19.66 G | 3.20 G | 0.77 s |

Lua went from 0.580 s to 0.546 s, and `table.sort` from 1.46 s to 1.37 s.

**Where the time goes.**  Loading is now a large share of SQLite's run.
The tier analyses and translates all 2,464 functions in 0.127 s:
arguments settle in 52 ms, translation takes 29 ms, and the shape
analysis takes the rest.  The LLVM tier compiled ahead of time and
loads in 3 ms.  Without loading, SQLite runs in about 0.64 s against
the LLVM tier's 0.61 s.  Lua loads in 0.035 s and then runs in about
0.51 s, against the LLVM tier's 0.57 s.

A note on measuring: a DBT built outside the tree needs
`runtime/builtins.c` beside it, or it installs no hooks (the Makefile
takes the hook tags from that source).  Round 4's "before" column was
measured without hooks; with them, round 3 takes 0.954 s on SQLite, so
that comparison stands.

### Round 7 of step 2: translating what turns hot (`S32_FTIER=jit`)

`S32_FTIER=jit[:N]` loads nothing at the start.  Each function begins
with a count of N (1000 then, 4000 since round 12).  The blocks count it down at the function's
entry and at each loop head inside a block.  At zero, a block sets a flag
and leaves to the dispatcher.  The dispatcher then runs a wave: every
function that has used a sixteenth of its count (a quarter since
round 12) is analysed and
translated, and each one's entry block is patched into a hook stub.

- **Entry patching, not flushing.**  The first instruction of the old
  entry block (its counter) becomes a branch to a new hook stub, so
  chained jumps and lookups all reach the tier.  Nothing is freed, so a
  wave may run at any depth, with tier or stub frames live on the host
  stack.  The stub is emitted into the cache only when there is room;
  there is no flush.
- **Calls to functions a later wave translates.**  A function translated
  early calls a function that is not yet translated by checking
  `ft_entries` first: its register entry if a later wave has translated
  it, the call out if not.  Before this, the calls between waves went
  through `tier_call` and the hook table, and SQLite made 33 million
  calls out instead of 23 million.
- **The hook table keeps its indices.**  A stub for an ordinary hook
  holds its index, so a wave appends its hooks, and a sorted index
  (`hook_order`) beside the table keeps lookups by halves.
- **The arguments of earlier waves are fixed.**  A wave settles only its
  own functions' arguments.  A function promised to a wave but not
  translated is not called directly by later ones.

Two defects in the counters' exit, both found before commit:
- At a loop head inside a block, a back-edge arrives with the loop's
  registers in host registers, unstored.  The exit stored only those
  dirty on the first pass.  Lua's string table became circular one run
  in ten (`luaS_newlstr` looped).  The exit now also stores the registers
  the loop writes, as the deferred side exits do.
- That fix first applied at a block's own start too, before its
  prologue, where host registers hold nothing yet.  The kit corpus's
  `test_dce_refs` printed a wrong sum.  The dead-temp scan also counts
  each counter as a point where every register is live.

The gate runs the Lua tests, SQLite and both differentials with
`S32_FTIER=jit:20` or `jit:5`.  With the second defect put back, it fails
every time.

| | translate all first | jit | LLVM tier |
|---|---|---|---|
| SQLite | 0.81 s | 0.72 s | 0.62 s |
| Lua | 0.55 s | 0.62 s | 0.58 s |

The counters cost 1-5% while code waits to be translated.  Lua loses
because `luaV_execute` is entered once, by the main chunk, and loops
from block to block through its jump table.  It never warms, and when
it does (counting every block start, at 20% for all block code), the
running activation stays in the blocks.  That wants on-stack
replacement: entering the tier's code for a function at a loop head from
an activation in the blocks.

### Round 8 of step 2: going on in the tier at a loop head

An activation the blocks are running when its function is translated
now moves into the tier at the next loop head it reaches (on-stack
replacement).  Lua's `luaV_execute` is the case: the main chunk enters it
once and it never returns.

- **Loop heads by function, not by block.**  The first time the blocks
  ask about a pc in a function, its backward branches and jumps are
  scanned; their targets are its loop heads.  The blocks count there
  wherever the head falls, at a block's start or partway, so a loop that
  runs from block to block (an interpreter's dispatch) is counted.  A
  function has two counters, one at its entry and one at its loop heads,
  and a wave takes it when either has used a sixteenth.
- **An entry at each loop head.**  Under the JIT, compile adds an entry
  at each loop head the blocks count.  It makes the state the code from
  the start would have made there:
  - the live registers come from cr;
  - the entry values of the callee-saved registers that differ come from
    the registers still holding them, or from the frame slots the blocks
    saved them in; they go into the copies in the frame and into cr;
  - sp at entry goes where the memory entry keeps it.

  A head where some entry value is in neither place gets no entry.
- **Driven by the counters.**  A function translated with such entries
  keeps its loop counter at 1.  The next time the blocks reach one of its
  loop heads, the dispatcher checks the frame and calls the entry; the
  blocks go on where it returns.  A head with no entry stops the counter.

The gate's JIT legs require entries at loop heads.  With the entry
values not written to cr, or sp at entry off by 16, they fail.

| | translate all first | jit (round 7) | jit, entries at loop heads | LLVM tier |
|---|---|---|---|---|
| SQLite | 0.81 s | 0.72 s | 0.71 s | 0.63 s |
| Lua | 0.55 s | 0.62 s | 0.53 s | 0.57 s |

Lua with the in-house JIT is now ahead of the LLVM tier.

### Round 9 of step 2: calls through pointers keep the convention

Pooled over eight sampled runs, SQLite's
`sqlite3VdbeRecordCompareWithSkip` took twice the LLVM tier's time.  The
hot spot was its return: some 22 callee-saved registers loaded from the
frame copies of their entry values and stored to cr, on every return.
That is the exact treatment, which a call through a pointer gave the
whole function (Round 2: every call through a pointer was exact).

A call through a pointer is made by C code, and the compiler that made
it assumed the callee keeps the convention, as it does for a direct
call.  So such a call now keeps it here too:
- the arguments and sp go to cr on the way out through the DBT;
- callee-saved registers stay where they are, and those in caller-saved
  host registers are kept in the frame around the call, as for any
  call;
- the function needs no frame copies of its entry values, and its
  returns write nothing back.

Exact calls remain for direct calls to functions that fail the shape
check.

Two ways of putting a callee-saved register's current value into cr had
been safe only under the exact treatment.  Both wrote over the entry
value that a restore reads from cr:
- the fast path to a translated callee stored callee-saved registers
  held in caller-saved host registers; the frame keeps them already
  (SQLite's legs failed);
- the slow path stored the register holding the pointer, when that was
  a callee-saved register: Lua's `precallC` calls through r12 (Lua's
  legs failed).

SQLite under the JIT: 0.694 s to 0.662 s (LLVM tier 0.622 s).  Lua:
0.526 s to 0.521 s.

### Round 10 of step 2: the routines the DBT does itself, without going out

Pooled over eight runs against the LLVM tier, what was left lay mostly in
calls out.  SQLite makes 23 million calls out:
- 8.1 million to memcpy and 7.6 million to memcmp, many through linker
  stubs;
- 2.7 million to `__udivdi3` and 2.5 million to `__moddi3`;
- the rest to memmove, memset and strchr.

Each call out followed the stubs, looked for a native routine, then
looked up the hook table, all from C.  A direct call can resolve all of
that when it is translated (`tier_known_call`), following the stubs:
- **The 64-bit divisions**, whose hooks stand for them, are done in
  line: `udiv` or `sdiv`, and `msub` for a remainder.  Truncation and
  wrap-around are what the hooks compute, `INT64_MIN / -1` included.
  Only a zero divisor goes out, so that the guest routine's own answer
  stands.
- **memcpy, memmove, memset and memcmp** become one host call with the
  arguments in registers.  When the range would fault, it makes the
  call out itself, so the guest routine faults where it would.

cr is left as the call out leaves it: the arguments and sp stored, a
stub's register set as the stub sets it, the results in r1 and r2.  The
tier's analysis treats the registers a call writes as clean afterwards,
and what follows reads them from cr.

Calls out under the JIT fell from 23.2 million to 1.7 million (0.4
million with everything translated at load).
`tools/dbt/tests/ftier-known.c` covers:
- divisions of every sign and edge;
- a zero divisor, called directly;
- the memory routines over sizes and overlaps;
- a memcpy into code that must fault.

`ftier-test.sh` runs it at load and under `jit:1`.  It fails with signed
division made unsigned, or with r2 left out of cr.

| | jit before | jit now | translate all first | LLVM tier |
|---|---|---|---|---|
| SQLite | 0.680 s | 0.615 s | 0.659 s | 0.651 s |
| Lua | 0.535 s | 0.529 s | | 0.595 s |

The in-house tier under the JIT is now ahead of the LLVM tier on both
benchmarks.

### What the tiers refuse, and longjmp (2026-12-22)

A review of the tier for what it assumes about programs found five
defects (tools/dbt/ISSUES.md, 37).  Two rules came of them, for both
tiers:

- **Nothing is taken from a program whose stack is more than calls and
  returns** (`dbt_tier_unfit`): one that unwinds, one that scans its own
  stack for pointers (ISLISP, xBase), one that switches stacks.  With
  `-v` the DBT says which.
- **longjmp is done by the host.**  It loads the registers as the guest's
  does and goes back to the dispatcher of the level that ran setjmp's
  caller, so no level is left behind.

### Round 11 of step 2: COBOL's shapes, and less fixed cost (2026-12-22)

Two aims: the constant work around every store, frame and call, and the
short COBOL report that ran slower under the tier than without it.

What every function pays:

- The W^X limit stays in x29, and the DBT's tables and routines are
  fields beside the register file, so a store's check is a compare and
  a branch and a call loads one address, not a 64-bit constant.
- The frame check is one subtract, shift and branch in line for a frame
  in the usual part of the stack; the whole check is out of line.
- sp stays in its host register across a call to a function of the tier.
- A call or a tail call to any hooked routine calls the hook in place.
- A loop-head entry of a function translated already no longer starts an
  empty wave.

What s32-cobc writes that the tier refused.  The report spent 73% of its
instructions in three pieces of code it would not take:

- **Paragraphs have no symbol.**  A PROCEDURE DIVISION looked like one
  function.  Every target of a call is a function's start now.
- **PERFORM comes back by an address in a register.**  A label whose
  address a function makes with `lui` and `addi` is a target of its
  indirect jumps.
- **PERFORM of a range in another part** jumps out with the frame up.
  The function is taken, and that jump goes back to the blocks.
- **Parts change callee-saved registers and say nothing.**  They are
  taken, write them back at each return, and are called exactly.

Best of 5, the same machine and hour (Gi: 10^9 host instructions):

| | plain | before | now |
|---|---|---|---|
| SQLite | 1.264 s | 0.631 s, 16.70 Gi | 0.623 s, 15.61 Gi |
| Lua | 1.179 s | 0.535 s, 16.48 Gi | 0.512 s, 14.47 Gi |
| COBOL report | 0.149 s | 0.188 s, 5.50 Gi | 0.127 s, 3.59 Gi |
| stage08 cc, one file | 0.115 s | 0.136 s, 2.19 Gi | 0.143 s, 2.29 Gi |

The compiler on one file is slower than without the tier, and a little
slower than before, although it retires a quarter fewer instructions:
0.1 s is too short to pay for the counters, the waves, and the pass of
DBT-38 (3 ms of it).

Checking this round found wrong answers the tier had been giving before
it: DBT-38, callees with conventions of their own, in both tiers, and
DBT-39, a counter inside a loop.

### Round 12 of step 2: short programs (2026-12-22)

Compiling one file with stage08 cc took 0.140 s under the JIT and
0.112 s without it: the waves took 84 ms, more than half of the run, and
only a fourteenth of that was making code.  The code made is the same,
word for word (`S32_FTIER_DUMP`, five programs whole); the time went to:

- **The instruction cache**, a quarter: each wave cleaned it from the
  start of the tier's buffer.  Now what the wave made, once.
- **The shape analysis**, most of the rest: it kept 280 bytes of state for
  each instruction and copied them at each step.  Now one state is
  carried along, and one kept where ways meet.  Liveness goes on from
  where it was when a callee's arguments grow.
- **The pass over the program for DBT-38**, 3 ms at the start: its inner
  loop has no branch now, and it waits for the first wave.
- **What is worth translating.**  A wave took all that had used a
  sixteenth of 1000, 62 calls; it takes about 50 microseconds to
  translate a function, and 62 calls do not earn that.  Now a quarter of
  4000.

Raising that share first cost Lua half its speed, for a reason of its own
(DBT-40): a jump to a function a later wave translates never found it.

| | plain | before | now |
|---|---|---|---|
| SQLite | 1.221 s | 0.589 s | 0.529 s |
| Lua | 1.133 s | 0.491 s | 0.488 s |
| COBOL report | 0.146 s | 0.126 s | 0.117 s |
| stage08 cc, one file | 0.111 s | 0.140 s | 0.095 s |
| stage08 cc, 22 files of its libc | 0.61 s | 1.09 s | 0.86 s |

The last row is 22 runs of 28 ms.  They still lose about 11 ms each: 2
ms for the pass, the rest waves that translate what the run then hardly
uses.  The analysis has no hot spot left; what would be next is waves on
another thread, at the price of runs that are not all alike.

### Round 13 of step 2: selects (2026-12-22)

clang writes `c ? T : F` as `F ^ ((T ^ F) & -c)`.  The blocks have made
one host `csel` of that since DBT-34, and the lifter does; the tier made
all five instructions, each waiting for the one before.  A program whose
time is in one such loop took 0.43 s in the blocks and 0.52 s in the tier.

`plan_selects` finds the form in straight-line code: the set leaves its
compare's flags, what only the select reads is not made, and the last
instruction is the `csel`.  It also takes the forms where the difference
is a constant, where T is not to be had and has to be made again, and
where F is 0.  Nothing made in between may write the flags; the emitter
looks at the host words to see that nothing did, and leaves the function
out if so.  `-v` tells how many were made.

That loop takes 0.35 s now.  SQLite has 2,086 selects and Lua 762, and
they gain 1-2%, which is within the noise: their selects are not where
they wait.  stage08 cc does not write the form.

regression/fuzz/tierfuzz.py is new with it: random functions that keep the
calling convention, which isafuzz.py's programs do not, so that the tier
had no fuzzer of its own below the compilers.  ftier-test.sh runs 300.

### Round 14 of step 2: a second thread (2026-12-22)

`S32_FTIER=bg[:N]` is `jit` with the waves made by a second thread while
the blocks run on.  A run of 30 ms lost 11 ms to `jit`; it loses nothing
to `bg`.

| | plain | `jit` | `bg` |
|---|---|---|---|
| 22 small compiles, stage08 cc | 0.60 s | 0.85 | 0.60 |
| one larger file | 0.111 | 0.096 | 0.066 |
| COBOL report | 0.146 | 0.120 | 0.114 |
| SQLite | 1.224 | 0.529 | 0.521 |
| Lua | 1.160 | 0.495 | 0.499 |

A wave has three steps now, in `jit` too.  The program's thread chooses
the functions (`wave_choose`); either thread makes them (`wave_make`);
the program's thread installs them (`wave_install`), when the first
counter runs out after they are made.  Until then what was made is out of
sight: fresh code, the hook table past its end, the loop-head entries and
the table of accesses past their published counts.  So there is no lock
on anything the running program reads; one word, `bg.state`, says whose
turn it is.  One wave at a time.  A function whose counter runs out in the
meantime counts on and comes back.  A fork waits for the wave under way,
and the child starts a thread of its own when it wants one.

N is 1000 in `bg` and 4000 in `jit`: waiting for a wave costs the program
nothing now, so it may as well come sooner.

What it costs: which call is the first to reach a translated function
differs from run to run.  What the program prints does not, but a fault
in the tier found under `bg` may not come twice.  `jit` stays, the same
every time, and is what to look for one with.

ThreadSanitizer (`make CC="cc -g -fsanitize=thread"`) reports nothing on
six programs, forks among them; it sees the DBT's own code, not what the
DBT writes.

### `bg` is the default (2026-12-23), arm64 and x86-64

Unset, `S32_FTIER` is `bg`; `off` (or empty) is no tier.  Unset, the tier
also keeps out of whatever cannot run with it or reports on the blocks
(docs/EMULATORS.md), and says nothing of a program it does not take.  The
gates run both ways: the differential harnesses have a `dbt-blocks` engine
beside `slow32-dbt`, isafuzz.py's `dbt-*` are the blocks and `dbt` is the
DBT as it comes, and ftier-test.sh's plain runs are `off`.

Every start pays for the scans of the program.  They were made cheaper
first: function_starts has a bitmap where it had a sort, and runs once.
On the Xeon, SQLite with nothing to do took 9.7 ms without the tier, 17.0
with it, and takes 12.6; with one query, 42, 55 and 51.  A program too
short for the tier to pay for that is where `off` is still faster.

On one processor (`taskset -c 0`) it still pays: Lua 0.84 s to 0.63,
SQLite 0.37 to 0.20.  It adds 2 MB to Lua's memory and 5 to SQLite's.
The selfhost bootstrap, stages 0 to 8, is no faster (243 s without, 249
with, one run each) and its 442 objects, archives and programs are the
same bytes.

The plan it was done to, of 2026-12-22: `S32_FTIER=bg` is used by hand for a while first, on
real work the gates do not cover, and then becomes what the DBT does
unasked.  To switch over:

- a setting that turns the tier off, for looking for a fault and for the
  gates' plain runs, which today are plain because nothing is set
  (ftier-test.sh, tierfuzz.py's `none`, the differential harnesses);
- the gates then run both ways, `jit:5` as well, being repeatable;
- the variables cut down to what cannot be guessed;
- docs/EMULATORS.md and its speeds.

The first day of it found DBT-42, the Forth kernel's labels taken for
functions, which stopped the bootstrap.

The suites of the other languages were run under `bg` and `jit:5` the same
day, each held to its own run without: Fortran (f77's suite, FCVS,
gfortran's corpus by flang and by f77, ffuzz.py), PL/I, Pascal, BASIC,
Prolog, Forth 2012, the kit's drivers, and LAPACK, whose 90 suites print the
same bytes.  They found DBT-43, wrong output from libf77's string
temporaries, and DBT-44, calls out of the tier that cost 13 ns more than
between blocks (5 since).  To do it again:

- most suites run on the interpreter unless `EMU` names the DBT, and
  short programs give `bg` nothing: `jit:5` is what tests those;
- `-I` turns the tier off, and LAPACK's run.py and ffuzz.py pass it;
- ISLISP, xBase and C++ that throws are not taken, by `dbt_tier_unfit`.

A fault met meanwhile: try `jit` and low counts (`jit:5`, `jit:20`) to
have it every time, and nothing set to see that it is the tier's.

### Paused here, 2026-12-21: what is left

With the JIT, the in-house tier is ahead of the LLVM tier on SQLite and
Lua.  The work stops here for now.  What is known to be left, in no
order:

- **Short programs.**  Much better since round 12, but a run of 30 ms
  still loses a third.  Waves on another thread are the next step there.
- **Inlining.**  What LLVM still does better: small helpers inlined into
  their callers (SQLite's `getCellInfo`, `moveToRoot`,
  `sqlite3PcacheRelease`).  The tier has no inliner.
- **Calls out that remain:** 1.7 million in SQLite under the JIT, 0.4
  million with everything translated at load: calls to functions not
  yet translated, and to natives through pointers.
- **Loop heads with no entry.**  A loop head where a callee-saved entry
  value is neither in a register nor in a frame slot gets no entry.
- **x86-64**: "The tiers on x86-64", below.
- **The environment variables**, below: to be cut down to what cannot
  be chosen automatically.  Likely that is `S32_FTIER` alone, as on or
  off, with the JIT as its behaviour.

### The tiers on x86-64 (queued 2026-12-22, for an x86-64 machine)

**Step 1 is done (2026-12-23, a Xeon 8259CL, LLVM 21):** `S32_TIER` runs on
x86-64, tier-test.sh 18 ok with nothing skipped.  The 40 hottest functions
in a library, medians of 9 alternating runs, the output the same:

| | blocks | with the library | |
|---|---|---|---|
| Lua (sort, calls, strings) | 0.84 s | 0.58 s | 1.46 |
| SQLite (tier-sqlite.sql) | 0.38 s | 0.19 s | 1.99 |

The blocks' return-address stack is on here, and a call out takes a
prediction it never put there.  That can only cost time, a prediction being
checked against lr; putting `ras_top` back after each one was tried and
made no difference in either program, so it is not done.

**Step 2 is done (2026-12-23, the same machine):** `S32_FTIER=all`, in
ftier_x64.c, with ftier.c as it was.
Medians of 9 alternating runs, translation at load included:

| | blocks | `S32_FTIER=all` | the LLVM library, 40 functions |
|---|---|---|---|
| Lua | 0.84 s | 0.65 s (1.30) | 0.57 s (1.48) |
| SQLite | 0.38 s | 0.30 s (1.25) | 0.19 s (1.99) |

SQLite's 2,648 functions take 64 ms of the 0.30 s to translate, which `jit`
would mostly save.  Ten registers are given to guest registers, rax, rcx and
rdx being kept for what must be made there.  Selects are made after all: SUB,
AND, OR and XOR have a second form that leaves the flags (`not` and `lea`, or
the SSE registers), used only between a set and a select by its flags, and
the select does without most of those.  tierfuzz.py found nothing in the
tier, and in the blocks a wrong select that had been there (DBT-47).

**Step 3 is done (2026-12-23, the same machine):** `jit` and `bg`, ftier.c
again as it was.  ftier-test.sh runs whole, 127 ok.  Medians of 9:

| | blocks | `all` | `jit` | `bg` | the LLVM library |
|---|---|---|---|---|---|
| Lua | 0.84 s | 0.65 s | 0.63 s (1.33) | 0.62 s (1.36) | 0.58 s (1.46) |
| SQLite | 0.38 s | 0.30 s | 0.20 s (1.94) | 0.17 s (2.20) | 0.19 s (2.03) |

The counter (`emit_ftier_count`, translate.c) is a `sub` in memory and a
`je`; what happens at zero is after the block, with the registers it has to
store noted where the counter is.  The entry block's first instruction, ten
bytes, becomes a `jmp`.  A function's stub is kept by a flush of the blocks
(DBT-48; arm64's is not yet).  `bg:5` under the thread sanitizer, Lua's
arithmetic.lua and tier-sqlite.sql: nothing said.

As it stood before: the DBT's own tier was split for this on
2026-12-22, the arm64 code it writes unchanged:

- `ftier.h`: the types and state both parts use, and the six things a host
  supplies (`ft_host_*`, each described there).
- `ftier.c`: every decision -- the shape check, liveness, selects, which
  guest register gets which host register, the waves, the second thread.
  It compiles without a warning for x86-64 now
  (`cc -arch x86_64 -DDBT_TIER=1 -c ftier.c`).
- `ftier_a64.c`: the registers, and the code.

What else is arm64's, and wants a twin:

| Where | What |
|---|---|
| tier.h | `DBT_TIER`, 0 on any other host |
| dbt.c | `dbt_tier_enter` and `dbt_tier_leave`: one save of the callee-saved registers, for a block and for a guest longjmp |
| dbt.c, `dbt_sigfault_handler` | the faulting access's registers, for `dbt_ftier_where`, in the numbering the host's part records |
| translate_a64.c, `emit_hook_stub_a64` | the stub that calls a tier's function: `tier_fn`, `tier_resumes` |
| translate_a64.c, `emit_ftier_count`, `dbt_ftier_patch_entry` and their callers | the counters of `jit` and `bg`, and the entry block turned into a stub |
| ftier-test.sh, tier-test.sh | the arm64 checks at the top |

In this order, each with its gate before the next:

1. **`S32_TIER`**, the LLVM tier.  It needs tier.h, `dbt_tier_enter` and the
   hook stub, and no emitter: LLVM writes the code.  tier-test.sh, and
   SQLite and Lua timed with and without.
2. **`S32_FTIER=all`**: `ftier_x64.c`.  Start with an `ft_host_compile` that
   refuses everything, then take instructions as they are written; a function
   it returns NULL for stays in the blocks.  tierfuzz.py with `all` from the
   first day.
3. **`jit`, then `bg`**: the counters and the patched entry.

What will differ from arm64:

- Fifteen usable registers and not thirty, three of them cr, memory and sp.
  `ft_host_regs` says how many there are; expect more in the frame, and
  smaller gains.
- Two-operand arithmetic, and nearly every instruction sets the flags, so
  `ft_host_keeps_flags` is true of little but moves and loads and few
  selects will be made as they stand (step 2's answer is above).
- Nothing is patched where another thread may be running it, and that should
  stay so, an x86-64 call's operand being free to straddle a cache line: a
  wave's calls are patched before it is installed, and an entry block by the
  thread that runs the program.
- Loads and stores are ordered more strongly, so a race that arm64 shows may
  not show there.  A change to the second thread is tested here too.
  (`make CC="cc -g -fsanitize=thread"`, `S32_FTIER=bg:5`.  The sanitizer
  loses some of its own stack on each guest longjmp and hangs after some
  tens of thousands: ftier-out.c wants smaller counts under it.)

A change to `ftier.c` is a change to both hosts: ftier-test.sh on each.

### The environment variables, for trimming later

The tier is still an experiment, so it is steered by environment
variables.  When the experiment ends, these are to be cut down to what
cannot be chosen automatically:

- `S32_FTIER`: off, a list of names or addresses, `all`, `all:A-B` (for
  bisecting), or `jit[:N]` (N is the count).
- `S32_FTIER_DUMP`: a file to append each function's host code to.
- `S32_FTIER_TRACE`: report each return to the blocks.
- `S32_TIER`: a library from the LLVM tier (tools/lifter/tier.py).

## Where this goes: the DBT by default, the lifter when it is not enough

The user's direction (2026-12-21): a program you develop runs under the
DBT, and for most programs that is fast enough.  When it is not, you
point the lifter at it.  So the two have different jobs:

- **The DBT's own tier is the default.**  It is general, needs no
  tools, and is held to the blocks by `ftier-test.sh`.  It gives up
  nothing the blocks guarantee: precise faults, W^X, the stack guard.
- **The lifter is the trump card.**  It is ahead-of-time, with LLVM's
  whole optimizer, for the program that has to go faster.  The LLVM
  tier stays the yardstick for the in-house one, function by function.
