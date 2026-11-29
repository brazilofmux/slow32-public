
   { s32/const.pas -- the SLOW-32 code generator's constants }
   rfirst = 11;        { the expression registers: r11 to r28, used as a stack }
   nregs = 18;
   offsl = -12;        { frame: static link (the enclosing block's frame) }
   offres = -16;       {        a function's result }
   offpar = -20;       {        the first parameter, then downward }
   nargreg = 8;        { parameters in r3 to r10; the rest above the frame }
