program p7(output, src, obj, ulib);

{ p7 -- an ISO 7185 Pascal compiler for SLOW-32, written in ISO 7185
  Pascal.

  build.sh makes p7.pas from these parts, in this order, because Pascal
  wants each declaration before its use and ISO 7185 has no modules:

     head.pas       the program heading, the front end's constants
     s32/const.pas  the code generator's constants
     types.pas      the front end's types
     s32/type.pas   the code generator's types
     vars.pas       the front end's variables
     s32/var.pas    the code generator's variables
     scan.pas       errors, the scanner, the symbol table
     s32/gen.pas    the code generator
     parse.pas      the parser, and the bodies of compiler and p7

  A port to another machine replaces the four files under s32/.

  The source keeps to ISO 7185 level 0, and away from what FPC 3.2.2
  -Miso gets wrong: label 0, a comment closed by the other kind of
  closer, and a goto from a procedure into the main program.  That is
  why everything but the program parameters lives inside the procedure
  compiler: an error anywhere leaves by a goto to compiler's label 99.

  Usage: p7 prog.pas prog.s [units]
  (the listing and the messages go to output; units, a library of Turbo
  units' sources, read only when the program asks for it with the
  directive $UNITLIB) }

var
   src, obj: text;
   ulib: text;          { the library a Turbo unit is found in by name }

procedure compiler;

label
   99;

const
   maxidlen = 250;     { significant characters in an identifier: all of
                         them }
   strmax = 1024;      { characters in a string constant }
   linemax = 256;      { characters of a source line read at a time;
                         a longer line comes in pieces }
   poolmax = 200000;   { characters of all identifiers in scope }
   symmax = 8000;      { identifiers in scope }
   typmax = 4000;      { types }
   parmax = 8000;      { formal parameters, all procedures }
   labmax = 1000;      { labels in scope }
   scopemax = 64;      { nested scopes }
   casemax = 4000;     { constants of the case statements being
                         compiled }
   fldmax = 8000;      { record fields, all records }
   fwdmax = 200;       { pointer types naming a type not yet declared }
   withmax = 32;       { nested with statements }
   setmax = 255;       { the largest set element }
   realmax = 4000;     { real constants }
   pcmax = 2000;       { PChar strings in one typed constant }
   incmax = 200;       { files included by one text }
   incpoolmax = 8000;  { the characters of their names }
   ppmax = 32;         { program parameters }
   plistmax = 64;      { parameters in one list }
   seqmax = 200000;    { statement sequences, all the program }
   pendmax = 1000;     { gotos to labels not yet defined }
   formax = 64;        { nested for statements }
   unitmax = 32;       { Turbo units, one compilation's }
   loopmax = 64;       { nested loops: BP 7's break and continue }
   nkw = 35;           { reserved words }
   nerr = 133;          { error messages }
