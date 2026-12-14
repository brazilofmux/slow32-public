# Appendix A: The Opcodes

Every instruction is one word whose low seven bits, the opcode, say
which instruction it is (chapter 3).  Of the 128 opcodes, 92 name an
instruction and 36 are illegal: executing one stops the program with
a fault, exit status 132, on every engine (chapter 7).

## The opcode map

The row gives the opcode's high bits and the column its low three; a
dot is an illegal opcode.

|   | x0 | x1 | x2 | x3 | x4 | x5 | x6 | x7 |
|---|---|---|---|---|---|---|---|---|
| 0x00 | ADD | SUB | XOR | OR | AND | SLL | SRL | SRA |
| 0x08 | SLT | SLTU | MUL | MULH | DIV | REM | SEQ | SNE |
| 0x10 | ADDI | ORI | ANDI | SLLI | SRLI | SRAI | SLTI | SLTIU |
| 0x18 | SGT | SGTU | SLE | SLEU | SGE | SGEU | XORI | MULHU |
| 0x20 | LUI | · | · | · | · | · | · | · |
| 0x28 | · | · | · | · | · | · | · | · |
| 0x30 | LDB | LDH | LDW | LDBU | LDHU | · | · | · |
| 0x38 | STB | STH | STW | · | · | · | · | ASSERT_EQ |
| 0x40 | JAL | JALR | · | · | · | · | · | · |
| 0x48 | BEQ | BNE | BLT | BGE | BLTU | BGEU | · | · |
| 0x50 | NOP | YIELD | DEBUG | FADD.S | FSUB.S | FMUL.S | FDIV.S | FSQRT.S |
| 0x58 | FEQ.S | FLT.S | FLE.S | FCVT.W.S | FCVT.WU.S | FCVT.S.W | FCVT.S.WU | FNEG.S |
| 0x60 | FABS.S | FADD.D | FSUB.D | FMUL.D | FDIV.D | FSQRT.D | FEQ.D | FLT.D |
| 0x68 | FLE.D | FCVT.W.D | FCVT.WU.D | FCVT.D.W | FCVT.D.WU | FCVT.D.S | FCVT.S.D | FNEG.D |
| 0x70 | FABS.D | FCVT.L.S | FCVT.LU.S | FCVT.S.L | FCVT.S.LU | FCVT.L.D | FCVT.LU.D | FCVT.D.L |
| 0x78 | FCVT.D.LU | · | · | · | · | · | · | HALT |

The integer instructions fill 0x00–0x20, the loads and stores
0x30–0x3A, control transfer 0x40–0x4D and floating point 0x53–0x78.
ASSERT_EQ (0x3F) and HALT (0x7F) sit at the ends of their rows, and
the other system instructions, NOP, YIELD and DEBUG, at 0x50–0x52.

## The instructions by opcode

The format is the field layout of chapter 3; the form is how the
assembler writes the instruction (chapter 8), and the chapter is where
it is described.  In a load or store, `rs1+imm` is the address; an
immediate may be negative (`rs1-8`).  A floating-point instruction on
doubles names the even register of each pair.

| Opcode | Instruction | Format | Assembly | Chapter |
|---|---|---|---|---|
| 0x00 | `ADD` | R | `add rd, rs1, rs2` | 4 |
| 0x01 | `SUB` | R | `sub rd, rs1, rs2` | 4 |
| 0x02 | `XOR` | R | `xor rd, rs1, rs2` | 4 |
| 0x03 | `OR` | R | `or rd, rs1, rs2` | 4 |
| 0x04 | `AND` | R | `and rd, rs1, rs2` | 4 |
| 0x05 | `SLL` | R | `sll rd, rs1, rs2` | 4 |
| 0x06 | `SRL` | R | `srl rd, rs1, rs2` | 4 |
| 0x07 | `SRA` | R | `sra rd, rs1, rs2` | 4 |
| 0x08 | `SLT` | R | `slt rd, rs1, rs2` | 4 |
| 0x09 | `SLTU` | R | `sltu rd, rs1, rs2` | 4 |
| 0x0A | `MUL` | R | `mul rd, rs1, rs2` | 4 |
| 0x0B | `MULH` | R | `mulh rd, rs1, rs2` | 4 |
| 0x0C | `DIV` | R | `div rd, rs1, rs2` | 4 |
| 0x0D | `REM` | R | `rem rd, rs1, rs2` | 4 |
| 0x0E | `SEQ` | R | `seq rd, rs1, rs2` | 4 |
| 0x0F | `SNE` | R | `sne rd, rs1, rs2` | 4 |
| 0x10 | `ADDI` | I | `addi rd, rs1, imm` | 4 |
| 0x11 | `ORI` | I | `ori rd, rs1, imm` | 4 |
| 0x12 | `ANDI` | I | `andi rd, rs1, imm` | 4 |
| 0x13 | `SLLI` | I | `slli rd, rs1, imm` | 4 |
| 0x14 | `SRLI` | I | `srli rd, rs1, imm` | 4 |
| 0x15 | `SRAI` | I | `srai rd, rs1, imm` | 4 |
| 0x16 | `SLTI` | I | `slti rd, rs1, imm` | 4 |
| 0x17 | `SLTIU` | I | `sltiu rd, rs1, imm` | 4 |
| 0x18 | `SGT` | R | `sgt rd, rs1, rs2` | 4 |
| 0x19 | `SGTU` | R | `sgtu rd, rs1, rs2` | 4 |
| 0x1A | `SLE` | R | `sle rd, rs1, rs2` | 4 |
| 0x1B | `SLEU` | R | `sleu rd, rs1, rs2` | 4 |
| 0x1C | `SGE` | R | `sge rd, rs1, rs2` | 4 |
| 0x1D | `SGEU` | R | `sgeu rd, rs1, rs2` | 4 |
| 0x1E | `XORI` | I | `xori rd, rs1, imm` | 4 |
| 0x1F | `MULHU` | R | `mulhu rd, rs1, rs2` | 4 |
| 0x20 | `LUI` | U | `lui rd, imm` | 4 |
| 0x30 | `LDB` | I | `ldb rd, rs1+imm` | 5 |
| 0x31 | `LDH` | I | `ldh rd, rs1+imm` | 5 |
| 0x32 | `LDW` | I | `ldw rd, rs1+imm` | 5 |
| 0x33 | `LDBU` | I | `ldbu rd, rs1+imm` | 5 |
| 0x34 | `LDHU` | I | `ldhu rd, rs1+imm` | 5 |
| 0x38 | `STB` | S | `stb rs1+imm, rs2` | 5 |
| 0x39 | `STH` | S | `sth rs1+imm, rs2` | 5 |
| 0x3A | `STW` | S | `stw rs1+imm, rs2` | 5 |
| 0x3F | `ASSERT_EQ` | R | `assert_eq rs1, rs2` | 7 |
| 0x40 | `JAL` | J | `jal rd, label` | 5 |
| 0x41 | `JALR` | I | `jalr rd, rs1, imm` | 5 |
| 0x48 | `BEQ` | B | `beq rs1, rs2, label` | 5 |
| 0x49 | `BNE` | B | `bne rs1, rs2, label` | 5 |
| 0x4A | `BLT` | B | `blt rs1, rs2, label` | 5 |
| 0x4B | `BGE` | B | `bge rs1, rs2, label` | 5 |
| 0x4C | `BLTU` | B | `bltu rs1, rs2, label` | 5 |
| 0x4D | `BGEU` | B | `bgeu rs1, rs2, label` | 5 |
| 0x50 | `NOP` | — | `.word 0x50` (see below) | 7 |
| 0x51 | `YIELD` | — | `yield` | 7 |
| 0x52 | `DEBUG` | R | `debug rs1` | 7 |
| 0x53 | `FADD.S` | R | `fadd.s rd, rs1, rs2` | 6 |
| 0x54 | `FSUB.S` | R | `fsub.s rd, rs1, rs2` | 6 |
| 0x55 | `FMUL.S` | R | `fmul.s rd, rs1, rs2` | 6 |
| 0x56 | `FDIV.S` | R | `fdiv.s rd, rs1, rs2` | 6 |
| 0x57 | `FSQRT.S` | R | `fsqrt.s rd, rs1` | 6 |
| 0x58 | `FEQ.S` | R | `feq.s rd, rs1, rs2` | 6 |
| 0x59 | `FLT.S` | R | `flt.s rd, rs1, rs2` | 6 |
| 0x5A | `FLE.S` | R | `fle.s rd, rs1, rs2` | 6 |
| 0x5B | `FCVT.W.S` | R | `fcvt.w.s rd, rs1` | 6 |
| 0x5C | `FCVT.WU.S` | R | `fcvt.wu.s rd, rs1` | 6 |
| 0x5D | `FCVT.S.W` | R | `fcvt.s.w rd, rs1` | 6 |
| 0x5E | `FCVT.S.WU` | R | `fcvt.s.wu rd, rs1` | 6 |
| 0x5F | `FNEG.S` | R | `fneg.s rd, rs1` | 6 |
| 0x60 | `FABS.S` | R | `fabs.s rd, rs1` | 6 |
| 0x61 | `FADD.D` | R | `fadd.d rd, rs1, rs2` | 6 |
| 0x62 | `FSUB.D` | R | `fsub.d rd, rs1, rs2` | 6 |
| 0x63 | `FMUL.D` | R | `fmul.d rd, rs1, rs2` | 6 |
| 0x64 | `FDIV.D` | R | `fdiv.d rd, rs1, rs2` | 6 |
| 0x65 | `FSQRT.D` | R | `fsqrt.d rd, rs1` | 6 |
| 0x66 | `FEQ.D` | R | `feq.d rd, rs1, rs2` | 6 |
| 0x67 | `FLT.D` | R | `flt.d rd, rs1, rs2` | 6 |
| 0x68 | `FLE.D` | R | `fle.d rd, rs1, rs2` | 6 |
| 0x69 | `FCVT.W.D` | R | `fcvt.w.d rd, rs1` | 6 |
| 0x6A | `FCVT.WU.D` | R | `fcvt.wu.d rd, rs1` | 6 |
| 0x6B | `FCVT.D.W` | R | `fcvt.d.w rd, rs1` | 6 |
| 0x6C | `FCVT.D.WU` | R | `fcvt.d.wu rd, rs1` | 6 |
| 0x6D | `FCVT.D.S` | R | `fcvt.d.s rd, rs1` | 6 |
| 0x6E | `FCVT.S.D` | R | `fcvt.s.d rd, rs1` | 6 |
| 0x6F | `FNEG.D` | R | `fneg.d rd, rs1` | 6 |
| 0x70 | `FABS.D` | R | `fabs.d rd, rs1` | 6 |
| 0x71 | `FCVT.L.S` | R | `fcvt.l.s rd, rs1` | 6 |
| 0x72 | `FCVT.LU.S` | R | `fcvt.lu.s rd, rs1` | 6 |
| 0x73 | `FCVT.S.L` | R | `fcvt.s.l rd, rs1` | 6 |
| 0x74 | `FCVT.S.LU` | R | `fcvt.s.lu rd, rs1` | 6 |
| 0x75 | `FCVT.L.D` | R | `fcvt.l.d rd, rs1` | 6 |
| 0x76 | `FCVT.LU.D` | R | `fcvt.lu.d rd, rs1` | 6 |
| 0x77 | `FCVT.D.L` | R | `fcvt.d.l rd, rs1` | 6 |
| 0x78 | `FCVT.D.LU` | R | `fcvt.d.lu rd, rs1` | 6 |
| 0x7F | `HALT` | — | `halt` | 7 |

The machine's own NOP, opcode 0x50, has no assembler mnemonic: `nop`
assembles to a word of zeros, `add r0, r0, r0`, which also does
nothing (chapters 4 and 8).  `slow32dis` shows a 0x50 it meets as
`nop`.

Every form in the table was assembled by `slow32asm` and disassembled
again, and gave the opcode listed; every illegal opcode was run on the
four engines of chapter 15, and faulted on each.
