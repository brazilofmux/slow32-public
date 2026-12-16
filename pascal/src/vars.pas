
var
   { the scanner }
   ch: char;                 { the character after the current symbol }
   atend: boolean;           { src is exhausted }
   curin: integer;           { the text read: 0 src, 1 ulib (a unit
                               found by name) }
   unitlib: boolean;         { the $UNITLIB directive: units found by
                               name, in ulib }
   { the units found by name: their names, each one's state (0 not
     seen, 1 on the path, 2 read), the order they are read in }
   lnm: array [1..unitmax] of idname;
   lnlen, lstate, lorder: array [1..unitmax] of integer;
   lntop, lotop: integer;
   { the source line being scanned (or a piece of a long one), read
     whole so that a listing shows it before any error in it }
   srcline: array [1..linemax] of char;
   srclen, srcpos: integer;  { its length, and the next character }
   { characters put back into the input, so a peek can cross a piece
     of a long line and the next read still sees them }
   holdn: integer;
   holdch: array [1..2] of char;
   srcmore: boolean;         { the line goes on past this piece }
   srccont: boolean;         { this piece is not the line's first }
   needline: boolean;        { the line end was taken: read the next }
   listing: boolean;         { each line goes to output as it is read
                               (a target sets it in ginit, a source
                               with $L+) }
   lineno: integer;          { the line ch is on }
   sy: symbol;               { the current symbol }
   instring: boolean;        { the scanner is inside a string }
   symline: integer;         { the line it started on }
   { a typed constant's PChars: each one's string is data of its own,
     after the constant's: its label, and its characters in parpool (or
     its one character, the length -1) }
   pclab, pcat, pclen: array [1..pcmax] of integer;
   pctop: integer;
   { the files included: the one being read, and those symline and
     prevline are lines of (0 none), and their names }
   curfile, symfile, prevfile, inctop, incpooltop: integer;
   incat, inclen: array [1..incmax] of integer;
   incpool: packed array [1..incpoolmax] of char;
   prevline: integer;        { the line the symbol before it started
                               on }
   ival: integer;            { snumber: its value }
   idbuf: packed array [1..maxidlen] of char;  { sident: lower case }
   idlen: integer;
   { sstring: its characters }
   strbuf: array [1..strmax] of char;
   strlen: integer;
   pending: boolean;         { a symbol was read ahead: pendsy }
   pendsy: symbol;
   kw: array [1..nkw] of kwname;
   kwsy: array [1..nkw] of symbol;
   lower: array [char] of char;     { lower case, whatever the character
                                      set }
   isletter, isdigit: array [char] of boolean;

   { the symbol table }
   pool: packed array [1..poolmax] of char;
   pooltop: integer;
   syms: array [1..symmax] of symrec;
   symtop: integer;
   { first symbol of each scope }
   scopesym: array [1..scopemax] of integer;
   { pool top when it opened }
   scopepool: array [1..scopemax] of integer;
   { first label of each scope }
   scopelab: array [1..scopemax] of integer;
   scopetop: integer;
   pars: array [1..parmax] of parrec;
   partop: integer;
   { parameter names, kept for a forward procedure's body }
   parpool: packed array [1..poolmax] of char;
   parpooltop: integer;
   typs: array [1..typmax] of typrec;
   typtop: integer;
   labs: array [1..labmax] of labrec;
   labtop: integer;
   tint, tbool, tchar: integer;   { the required types }
   tnil, tempty: integer;          { the types of nil and of [] }
   treal, ttext: integer;
   inputsym, outputsym: integer;   { the required files }
   { program parameters other than input and output: name, and the label
     of the file variable they name }
   ppname, pplen, pplab: array [1..ppmax] of integer;
   ppdecl: array [1..ppmax] of boolean;   { a variable now }
   stdtop: integer;          { the last standard identifier }
   pptop: integer;
   reals: array [1..realmax] of realrec;
   realtop: integer;
   realexp: integer;               { srealnum: its value is
                                     realdig[1..realnd] times ten to
                                     this }
   { a real literal's digits }
   realdig: array [1..maxidlen] of integer;
   realnd: integer;
   flds: array [1..fldmax] of fldrec;
   fldtop: integer;
   { the type of a string constant of each length, made once }
   strtypes: array [1..strmax] of integer;
   { set of each host type, made
                                                once
     }
   settypes: array [1..typmax] of integer;
   { pointer types whose target is named later in the type
                                                part: the type ...
     }
   fwdptr: array [1..fwdmax] of integer;
   fwdname, fwdlen: array [1..fwdmax] of integer;  { ... and the name }
   fwdtop: integer;
   { the records of open with statements, innermost last }
   withs: array [1..withmax] of item;
   withtyp: array [1..withmax] of integer;
   withtop: integer;
   intypepart: boolean;     { a pointer's target may be named later }

   active: array [0..scopemax] of integer;  { the routine whose body is
                                              being compiled at each
                                              level }
   casev: array [1..casemax] of integer;    { case constants seen, all
                                              open case statements }
   casetop: integer;
   framelow: array [0..scopemax] of integer;  { each open block's lowest
                                                frame offset }
   { each open block's frame word for its stack pointer after value
     conformant arrays are copied, or 0 }
   framedyn: array [0..scopemax] of integer;
   lastvar: integer;         { the variable the last designator named
                                     whole, or 0 }
   forvars: array [1..formax] of integer;   { open for statements'
                                              controls }
   fortop: integer;
   { each open scope's serial }
   scopeid: array [1..scopemax] of integer;
   scopeserial: integer;
   { statement sequences: the enclosing one, and the statement depth it
     was opened at }
   seqparent, seqd: array [1..seqmax] of integer;
   seqtop, curseq, stmtdepth: integer;
   { each block's outermost sequence }
   blockseq: array [0..scopemax] of integer;
   { gotos ahead of their label: the label, the goto's sequence (0: from
     a nested routine) }
   pendlab, pendseq: array [1..pendmax] of integer;
   pendtop: integer;
   level: integer;           { static level of the block being compiled;
                               0 = program }
   errors: integer;
   { the era's extensions are taken (a target sets this in ginit, a
     source with $E+): otherwise, external, fortran, segment }
   extend: boolean;
   unitmode: boolean;        { compiling a segment, not a program }
   { Turbo Pascal's dialect (docs/plans/turbo.md): a target sets it in
     ginit, a source with $MODE TURBO }
   turbo: boolean;
   rangecheck: boolean;      { index and subrange checks: Turbo's $R }
   begun: boolean;           { the first symbol is read: too late to
                               change the dialect }
   { Turbo's integer types; its longint is tint, and its integer
     tint16 }
   tshort, tbyte, tint16, tword: integer;
   tptr: integer;            { Turbo's untyped pointer }
   tvoid: integer;           { an untyped var parameter's type }
   sigcount: integer;        { procedural types' signatures made }
   callvia: boolean;         { the call is through a procedural
                               variable, its code address in viatemp }
   viatemp: item;
   { Turbo's objects: a method call's Self, its instance's address kept
     in a temporary; the procedure method just called (no value); the
     object type whose methods are being declared }
   selfvia: boolean;
   selftemp: item;
   methcalled: boolean;
   methfunc: boolean;        { and it was a function }
   asmbody: boolean;         { the routine about to be compiled is
                               Turbo's assembler one }
   astarget: boolean;        { withfield resolves an assignment's
                               target: a function method's own name
                               is its result }
   selftyp: integer;
   deftype: integer;         { the type symbol a type part is defining }
   { an open with record that is a method's Self: its parameter's
     symbol, read again at each use }
   withself: array [1..withmax] of integer;
   randsym: integer;         { Turbo's RandSeed }
   tpstrs: array [0..255] of integer;   { Turbo's string[n] types }
   { Turbo units: the ones whose interfaces this compilation has read,
     in order (a unit's own, last): name in parpool, its scope's
     symbols, its initialisation's symbol }
   uname, ulen, ufirst, ulast, uinit, uexports:
      array [1..unitmax] of integer;
   unittop: integer;
   { the units the text being read names in its uses clauses, in order:
     its own names begin after unitend, where the last unit read
     ended }
   vis: array [1..unitmax] of integer;
   vistop, unitend: integer;
   curunit: integer;         { the unit being compiled, or 0 }
   textunit: integer;        { the unit whose text is being read (a
                               used one), or 0 }
   usedtext: boolean;        { the text being read is a used unit's }
   ininterface: boolean;     { declaring a unit's interface }
   declunit: integer;        { the unit whose interface it is }
   ownunit: boolean;         { that unit's own compilation }
   headonly: boolean;        { an interface's routine heading }
   crtused: boolean;         { the Crt unit is used: a write statement
                               ends with p7_wend }
   { Turbo's conditional compilation: the names defined, the open
     conditionals whose text is being compiled, and what the comment
     just read asks to be passed over (1: to $ELSE or $ENDIF, 2: to
     $ENDIF) }
   defs: array [1..32] of condname;
   deftop: integer;
   cdepth: integer;
   condskip: integer;
   qcheck: boolean;          { BP 7's $Q: integer overflow checked }
   fullbool: boolean;        { Turbo's $B+: and, or not short-cut }
   stackchk: boolean;        { Turbo's $S+: the stack checked }
   n87: boolean;             { Turbo's $N+: the 8087's output }
   tufile: integer;          { Turbo's untyped file type, once made }
   tpchar: integer;          { BP 7's PChar }
   topenstr: integer;        { BP 7's OpenString }
   { Turbo's ^X: whether ^ may start one here, whether the string just
     scanned was one alone, and its letter (^T in a type is a pointer
     to T) }
   caretok, caretlone: boolean;
   caretch: char;
   { the open loops, innermost last: where break and continue go, and
     the stack's depth at the loop }
   lbrk, lcont, ldep: array [1..loopmax] of integer;
   looptop: integer;
   iochk: boolean;           { Turbo's $I: an I/O error ends the
                               program (else IOResult has it) }
   vstrict: boolean;         { Turbo's $V: a var string parameter's
                               actual has its very length }
   { each open block's label before its epilogue: Turbo's exit }
   exitlab: array [0..scopemax] of integer;
