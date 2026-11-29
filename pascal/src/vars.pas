
var
   { the scanner }
   ch: char;                 { the character after the current symbol }
   atend: boolean;           { src is exhausted }
   lineno: integer;          { the line ch is on }
   sy: symbol;               { the current symbol }
   symline: integer;         { the line it started on }
   ival: integer;            { snumber: its value }
   idbuf: packed array [1..maxidlen] of char;  { sident: lower case }
   idlen: integer;
   strbuf: array [1..strmax] of char;          { sstring: its characters }
   strlen: integer;
   pending: boolean;         { a symbol was read ahead: pendsy }
   pendsy: symbol;
   kw: array [1..nkw] of kwname;
   kwsy: array [1..nkw] of symbol;
   lower: array [char] of char;     { lower case, whatever the character set }
   isletter, isdigit: array [char] of boolean;

   { the symbol table }
   pool: packed array [1..poolmax] of char;
   pooltop: integer;
   syms: array [1..symmax] of symrec;
   symtop: integer;
   scopesym: array [1..scopemax] of integer;   { first symbol of each scope }
   scopepool: array [1..scopemax] of integer;  { pool top when it opened }
   scopelab: array [1..scopemax] of integer;   { first label of each scope }
   scopetop: integer;
   pars: array [1..parmax] of parrec;
   partop: integer;
   parpool: packed array [1..poolmax] of char;  { parameter names, kept for
                                                  a forward procedure's body }
   parpooltop: integer;
   typs: array [1..typmax] of typrec;
   typtop: integer;
   labs: array [1..labmax] of labrec;
   labtop: integer;
   tint, tbool, tchar: integer;   { the required types }
   tnil, tempty: integer;          { the types of nil and of [] }
   treal, ttext: integer;
   inputsym, outputsym: integer;   { the required files }
   ppname, pplen, pplab: array [1..ppmax] of integer;  { program parameters
                                     other than input and output: name, and
                                     the label of the file variable they name }
   pptop: integer;
   reals: array [1..realmax] of realrec;
   realtop: integer;
   rval: integer;                  { srealnum: its entry in reals }
   realdig: array [1..maxidlen] of integer;   { a real literal's digits }
   realnd: integer;
   flds: array [1..fldmax] of fldrec;
   fldtop: integer;
   strtypes: array [1..strmax] of integer;   { the type of a string constant
                                                of each length, made once }
   settypes: array [1..typmax] of integer;   { set of each host type, made once }
   fwdptr: array [1..fwdmax] of integer;     { pointer types whose target
                                                is named later in the type
                                                part: the type ... }
   fwdname, fwdlen: array [1..fwdmax] of integer;  { ... and the name }
   fwdtop: integer;
   withs: array [1..withmax] of item;        { the records of open with
                                                statements, innermost last }
   withtyp: array [1..withmax] of integer;
   withtop: integer;
   intypepart: boolean;     { a pointer's target may be named later }

   active: array [0..scopemax] of integer;  { the routine whose body is
                                              being compiled at each level }
   casev: array [1..casemax] of integer;    { case constants seen, all open
                                              case statements }
   casetop: integer;
   framelow: array [0..scopemax] of integer;  { each open block's lowest
                                                frame offset }
   level: integer;           { static level of the block being compiled; 0 = program }
   errors: integer;
