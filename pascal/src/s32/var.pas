
   { s32/var.pas -- the SLOW-32 code generator's variables }
   rh: integer;        { expression registers in use: r11 .. r10+rh }
   ispad: array [0..nregs] of boolean;  { a slot skipped so a double's
                                          pair starts at an even
                                          register }
   labcnt: integer;    { assembly labels made }
   pc: integer;        { bytes of code emitted, for branch distances }
   depth: integer;     { bytes pushed on the stack since the statement
                         began: spills, arguments past the eighth, set
                         temporaries }
   argmem: integer;    { argument words of the call about to be made
                         that wait in storage, the first ones, or 0 }
   argadr: integer;    { and the depth of their temporary }
   curframe: integer;  { the frame size of the block whose body is being
                         compiled: a label resets the stack pointer from
                         it }
   stdlab: array [1..9] of integer;  { the labels of input, output
                                       and Turbo's RandSeed }
   stdsize: integer;   { the files' size }
   stdvsize: integer;  { RandSeed's }
   quietdata: boolean; { a used unit's typed constant: nothing
                         emitted }
   asmblocks: integer; { asm blocks made: their labels' numbers }
   asmbol: boolean;    { an asm block's line not begun }
   curdyn: integer;    { the block's frame word holding its stack
                         pointer after value conformant arrays were
                         copied below the frame, or 0: a label resets
                         from it }
