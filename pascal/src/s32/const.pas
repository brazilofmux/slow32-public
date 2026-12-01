
   { s32/const.pas -- the SLOW-32 code generator's constants }
   rfirst = 11;        { the expression registers: r11 to r28, used as a
                         stack }
   nregs = 18;
   offsl = -12;        { frame: static link (the enclosing block's
                         frame) }
   offres = -20;       {        a function's result, 8 bytes }
   nargreg = 8;        { argument words in r3 to r10; the rest above the
                         frame }
   { storage the target decides; the front end lays out types with
     these }
   scalarsize = 4;     { integer, boolean, char, enumeration, subrange,
                         pointer }
   realsize = 8;       { real }
   setsize = 32;       { a set: 256 bits }
   filehdr = 32;       { a file variable's run-time state, before its
                         buffer }
   tprec = 256;        { Turbo: TP's file record (TextRec's layout)
                         before that state }
   cpusym = 'cpuslow32       ';  { Turbo: the machine's conditional
                                   symbol, for asm blocks }
   extlen = 31;        { characters kept of an external name }
   unitlen = 31;       { a Turbo unit's name: the characters that
                         must differ }
