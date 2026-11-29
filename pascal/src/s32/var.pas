
   { s32/var.pas -- the SLOW-32 code generator's variables }
   rh: integer;        { expression registers in use: r11 .. r10+rh }
   labcnt: integer;    { assembly labels made }
   pc: integer;        { bytes of code emitted, for branch distances }
