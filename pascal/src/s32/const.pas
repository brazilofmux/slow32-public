
   { s32/const.pas -- the SLOW-32 code generator's constants }
   rfirst = 11;        { the expression registers: r11 to r28, used as a stack }
   nregs = 18;
   offsl = -12;        { frame: static link (the enclosing block's frame) }
   offres = -20;       {        a function's result, 8 bytes }
   nargreg = 8;        { argument words in r3 to r10; the rest above the frame }
