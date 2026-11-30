
   { s32/var.pas -- the SLOW-32 code generator's variables }
   rh: integer;        { expression registers in use: r11 .. r10+rh }
   ispad: array [0..nregs] of boolean;  { a slot skipped so a double's pair
                                          starts at an even register }
   labcnt: integer;    { assembly labels made }
   pc: integer;        { bytes of code emitted, for branch distances }
   depth: integer;     { bytes pushed on the stack since the statement began:
                         spills, arguments past the eighth, set temporaries }
   curframe: integer;  { the frame size of the block whose body is being
                         compiled: a label resets the stack pointer from it }
