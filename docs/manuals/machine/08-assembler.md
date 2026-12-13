# The Assembler

SLOW-32 has two assemblers, and they read the same language.

- **slow32asm** is a C program that runs on the host, in
  `tools/assembler`.  It is the one the compilers' output normally goes
  through: clang, flang, Free Pascal and the compilers for COBOL,
  Fortran 77 and PL/I write assembly language for it.
- **s32-as** is part of the self-hosted kit: a SLOW-32 program,
  `s32-as.s32x`, which runs on the machine itself.  It assembles what
  stage08 cc writes, and with the kit's compiler and linker it lets
  SLOW-32 build programs with no host compiler at all.

Both write an object file, `.s32o` (chapter 10), and where both accept
a source file, they write the same bytes for it.  The regression
suite holds them to that (`regression/run-as-differential.sh`).  Each
also accepts a few things the other does not; the last section of this
chapter lists them.

```
slow32asm prog.s prog.s32o
slow32-dbt s32-as.s32x prog.s prog.s32o
```

When a source file has an error, either assembler names the line,
writes no object file and ends with a status other than 0.  Neither
guesses: an operand it cannot read, a value too big for its field, a
missing operand or an extra one is an error.

## Lines

A source file is a sequence of lines.  Each line holds at most one
label, then at most one instruction or directive, then perhaps a
comment:

```
loop:   addi    r2, r2, -1          # count down
        bne     r2, r0, loop
```

- A **comment** begins with `#` and runs to the end of the line.  A `#`
  inside a string is part of the string.
- A **label** is a name followed by a colon.  It names the address
  where the next byte will go, in the current section.  A label may
  stand on a line of its own.  One name may be defined only once in a
  file.
- An **instruction** is a mnemonic and its operands, separated by
  commas.  Write mnemonics in lower case.
- A **directive** begins with a dot and tells the assembler something
  other than an instruction: which section to fill, a constant to
  emit, a symbol to export.

Names are made of letters, digits, `_`, `.` and `$`, and do not begin
with a digit.  There are no numeric local labels (`1:` and `1b`).  A
name that begins with `.L` is kept out of the object file's symbol
table, the convention for labels inside a routine; every other label
is listed, as a local symbol unless `.globl` exports it.

## Registers

| Written | Register |
|---|---|
| `r0` to `r31` | that register |
| `zero` | `r0` |
| `sp` | `r29` |
| `fp` | `r30` |
| `lr`, `ra` | `r31` |

Chapter 9 explains the roles behind the names.  There are no other
aliases: the assemblers do not know RISC-V's `a0` or `t0`.

## Numbers and expressions

A number is decimal (`42`), hexadecimal (`0x2A`) or octal with a
leading zero (`052`).  There are no binary numbers and no character
constants: write the code of a character as a number.  A number wider
than 32 bits is an error, except in `.quad`.

Where an operand takes a value, it may be an expression: numbers and
symbols combined with `+`, `-`, `*`, `/` and parentheses.  A symbol in
an expression is either a constant set by `.equ`, whose value is known,
or an address, which only the linker knows.  An address may be added
to or subtracted from a number, and inside a section the difference
of two labels is a number too, but nothing else may be done with it.

An address goes into an instruction through one of four operators,
which split it into the instruction's fields (chapter 3):

| Operator | Value |
|---|---|
| `%hi(sym)` | the upper 20 bits, for `lui`, adjusted for the sign of the lower 12 |
| `%lo(sym)` | the lower 12 bits, for `addi`, a load or a store |
| `%pcrel_hi(sym)` | the upper bits of the distance from this instruction to `sym` |
| `%pcrel_lo(label)` | the lower bits, where `label` marks the `%pcrel_hi` |

An address without an operator cannot be an instruction's immediate.
The assemblers refuse it, and ask for `%hi` or `%lo`.

## Sections

| Directive | Section |
|---|---|
| `.text` | code |
| `.rodata` | read-only data |
| `.data` | data that may be written |
| `.bss` | data that starts as zeros and takes no room in the file |
| `.section name` | the section `name` belongs to |

Output goes to the code section until a directive says otherwise.
`.section` takes the names compilers use and maps each to one of the
four by its prefix: `.rodata.str1.1` is read-only data, `.data.rel` is
data, `.bss.counts` is bss, and so on.  Chapter 10 describes the
sections and the extra ones (`.init_array`, the exception tables) that
the linker treats specially.

## Data

| Directive | Emits |
|---|---|
| `.byte v, ...` | bytes; each value −128 to 255 |
| `.half v, ...`, `.short` | halfwords; each −32768 to 65535 |
| `.word v, ...`, `.long` | words; a number, an address or a label difference |
| `.quad v, ...` | doublewords; a number up to 64 bits, or a constant |
| `.ascii "s", ...` | the bytes of each string |
| `.asciz "s", ...`, `.string` | the bytes of each string, each followed by a 0 |
| `.space n [, v]`, `.zero n` | `n` bytes of `v`, or of 0 |
| `.align n`, `.p2align n` | zeros up to a multiple of 2^n bytes |
| `.balign n` | zeros up to a multiple of `n` bytes |
| `.comm name, size [, align]` | a common symbol: `size` bytes of bss, allocated once by the linker however many files declare it |

A value too wide for its directive is an error, not cut short.  All
values are stored little-endian.  `.word` with an address leaves a
relocation for the linker to fill in, which is how a table of
pointers is built.

A string is written in double quotes, with these escapes:

| Escape | Byte |
|---|---|
| `\n` `\t` `\r` | newline, tab, carriage return |
| `\a` `\b` `\f` `\v` | alert, backspace, form feed, vertical tab |
| `\\` `\"` | a backslash, a double quote |
| `\` and 1 to 3 octal digits | that byte: `\0`, `\101` |
| `\x` and 1 or 2 hex digits | that byte: `\x41` |

Any other character after a backslash stands for itself.  There is no
directive for a floating-point constant; write its encoding with
`.word` or `.quad` (chapter 6).

This program prints a table of strings through a table of their
addresses, which the linker fills in:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        stw     sp+4, r20
        addi    r20, r0, 0          # the index, 0 to 2
next:
        slli    r2, r20, 2          # times 4: a word per entry
        lui     r3, %hi(names)
        addi    r3, r3, %lo(names)
        add     r3, r3, r2
        ldw     r3, r3+0            # the entry: a string's address
        jal     r31, puts
        addi    r20, r20, 1
        addi    r2, r0, COUNT
        blt     r20, r2, next
        addi    r1, r0, 0
        ldw     r20, sp+4
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .equ    COUNT, 3
        .section .rodata
names:  .word   one, two, three     # three addresses
one:    .asciz  "one"
two:    .asciz  "tw\157"            # an octal escape: 'o'
three:  .asciz  "th\x72ee"          # a hex escape: 'r'
```
```{.output}
one
two
three
```

## Symbols

| Directive | Effect |
|---|---|
| `.globl name`, `.global` | export `name` to other files |
| `.weak name` | export `name`, and let a definition elsewhere replace it |
| `.equ name, value`, `.set` | make `name` a constant |

A symbol used but not defined in the file is left for the linker to
find in another file.

An `.equ` constant may be used anywhere a number may: in an
instruction's immediate, with `%hi` and `%lo`, and in data.

The assemblers accept and ignore the directives compilers write for
other tools: `.type`, `.size`, `.file`, `.ident`, `.loc`, `.hidden`,
`.local`, `.internal`, `.protected`, `.addrsig`, `.attribute`,
`.option` and the `.stab` family.  slow32asm reads the `.cfi_`
directives and writes the unwinding tables that C++ exceptions need
(chapter 10); s32-as ignores them.  Any other directive is an error.

## Instructions

Each instruction takes the operands chapters 4 to 7 give it, and only
those: a missing operand or an extra one is an error.  A load or a
store takes its address in any of three forms:

| Form | Load | Store |
|---|---|---|
| base and offset | `ldw r2, sp+8` | `stw sp+8, r2` |
| RISC-V's form | `ldw r2, 8(sp)` | `stw r2, 8(sp)` |
| three operands | `ldw r2, sp, 8` | `stw sp, r2, 8` |

The first is what the compilers write and the disassembler prints.
The offset may be a number, a constant or a `%lo`.

The assemblers also accept these instructions, which the machine does
not have, and write them as ones it does:

| Written | Assembled as |
|---|---|
| `li rd, value` | `addi rd, r0, value`, or `lui` and `addi` |
| `la rd, sym` | `lui rd, %hi(sym)` and `addi rd, rd, %lo(sym)` |
| `mv rd, rs` | `add rd, rs, r0` |
| `neg rd, rs` | `sub rd, r0, rs` |
| `not rd, rs` | `sub rd, r0, rs` and `addi rd, rd, -1` |
| `seqz rd, rs` | `seq rd, rs, r0` |
| `snez rd, rs` | `sne rd, rs, r0` |
| `nop` | `add r0, r0, r0` |
| `bgt`, `ble`, `bgtu`, `bleu` | the opposite branch with the operands swapped |
| `j label`, `tail label` | `jal r0, label` |
| `jal label`, `call label` | `jal r31, label` |
| `jr rs` | `jalr r0, rs, 0` |
| `ret` | `jalr r0, r31, 0` |

`yield` and `halt` take no operands; as the compilers write them,
`yield r0, r0, 0` and `halt r0, r0, 0`, the operands are accepted and
make no difference.

A branch whose target is out of reach becomes the opposite branch
around a `jal` (chapter 5).  A `jal` whose target is in another file
is the linker's to resolve, and a target out of a `jal`'s reach gets a
jump through a register from the linker (chapter 10).

## What the assemblers refuse

Both assemblers stop at an error, rather than write an object file
that does something other than what the source says.  Among the
errors:

- an immediate that does not fit its field, and a value that does not
  fit its data directive;
- an operand that is not a register, a number or an expression, and
  text left over after the operands;
- an odd register where a double or a 64-bit integer is meant;
- a label defined twice, and an unknown directive or instruction.

```{.asm .refuse expect="does not fit a byte"}
        .data
        .byte   300
```

```{.asm .refuse expect="duplicate label"}
        .text
start:  addi    r2, r0, 1
start:  halt
```

## Where the two differ

| | slow32asm | s32-as |
|---|---|---|
| Mnemonics and register names | any case | lower case |
| `sp+8` and `8(sp)` addresses | yes | no: `sp, 8` only |
| `.equ` used before it is set | yes | no |
| `.section` with an unknown name | refused | placed by its flags |
| `.weak` | a weak symbol | ignored |
| `.cfi_` directives | unwinding tables | ignored |

The middle two rows matter most: compiler output written for
slow32asm, with `sp+8` addresses, does not go through s32-as.  stage08
cc writes the three-operand form, which both accept.
