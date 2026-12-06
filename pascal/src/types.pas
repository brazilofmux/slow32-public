
type
   symbol = (sident, snumber, srealnum, sstring, splus, sminus, sstar,
             sslash, seql, sneq, slss, sleq, sgtr, sgeq,
             slparen, srparen, slbrack, srbrack, scomma, ssemicolon,
             scolon, sbecomes, speriod, sdotdot, sarrow,
             sand, sarray, sbegin, scase, sconst, sdiv, sdo, sdownto,
             selse, send, sfile, sfor, sfunction, sgoto, sif, sin,
             slabel, smod, snil, snot, sof, sor, spacked, sprocedure,
             sprogram,
             srecord, srepeat, sset, sthen, sto, stype, suntil, svar,
             swhile, swith,
             sshl, sshr, sxor, sstrkw,   { Turbo Pascal's, in its
                                           mode only }
             sunitkw, sinterface, simpl, suses,
             sat,                { Turbo's @, address of }
             sobject, sctor, sdtor, sasm, sinherited, sprivate,
             seof);

   kwname = packed array [1..9] of char;
   ctlname = packed array [1..32] of char;   { Turbo's ^X letters }
   pcword = packed array [1..11] of char;    { a name for the PC }
   optname = packed array [1..8] of char;   { a directive's word }
   word14 = packed array [1..14] of char;
   condname = packed array [1..63] of char;  { a $DEFINE's name: TP
                                                compares 63 characters }
   cond16 = packed array [1..16] of char;    { one written in p7 }
   idname = packed array [1..maxidlen] of char;

   idclass = (cconst, ctype, cvar, cproc, cfunc, cstdproc, cstdfunc,
              cbound,     { a conformant array's bound: adr holds it }
              cunit,      { a Turbo unit's name: val its index }
              clabel,     { a Turbo label's name: val its number,
                            past 9999 }
              cpc);       { a Turbo name for the PC itself (Mem, Port,
                            Intr...): refused by name }

   typform = (fint, fbool, fchar, fenum, fsubr, fpointer,
              farray, frecord, fset, freal, ffile,
              fstr,     { Turbo's string[n]: a length byte, n chars }
              fproc);   { Turbo's procedural type: base its signature,
                          a routine's symbol }

   { a front-end operand: what the code generator is handed }
   itemmode = (mconst,   { val }
               mglob,    { static data: label adr }
               mlocal,   { a frame variable: level lev, offset adr }
               mind,     { an address in register r, plus adr }
               mreg,     { a value in register r }
               mtemp,    { a set temporary on the stack, made at depth
                           adr }
               mstk);    { an address kept in a stack slot made at depth
                           lev, plus adr: a with statement's record }

   item = record
             mode: itemmode;
             typ: integer;
             val: integer;
             lev: integer;
             adr: integer;
             r: integer;
             pk: boolean;    { a byte: an element of a packed array }
             novar: boolean  { a component of a packed structure, or a
                               tag field: no variable parameter may be
                               it }
          end;

   symrec = record
               name: integer;      { first character in pool }
               len: integer;
               cls: idclass;
               typ: integer;       { the type; a function's result }
               lev: integer;       { the level it is declared at }
               adr: integer;       { variable: offset or label; proc:
                                     label }
               val: integer;       { constant's value; std routine's
                                     code }
               isvarpar: boolean;  { a variable parameter: adr holds its
                                     address }
               npar: integer;      { procedure: number of parameters }
               nw: integer;        { procedure: words its parameters
                                     take }
               par: integer;       { procedure: index of the first in
                                     pars }
               fwd: boolean;       { procedure: declared forward, body
                                     to come }
               isformal: boolean;  { procedure: a procedural parameter;
                                     adr holds its code address and
                                     static link }
               threat: boolean;    { variable: assigned from a nested
                                     routine, so not a for statement's
                                     control }
               resset: boolean;    { function: its result is assigned
                                     somewhere }
               usedid: integer;    { the scope (by serial) that last
                                     named it from inside }
               ext: integer;       { routine: 0 here, 1 external, 2
                                     fortran, 3 exported from a
                                     segment or unit }
               unit: integer;      { the Turbo unit whose interface
                                     declares it, or 0 }
               uord: integer;      { and its place among the unit's
                                     exports (0 its initialisation):
                                     what a generator names it by }
               objt: integer;      { a Turbo method: its object type }
               isconstpar: boolean; { BP 7's const parameter: not
                                      to be assigned }
               alias: boolean;     { Turbo's absolute: another's
                                     storage, not its to open or
                                     close }
               isparam: boolean    { a formal parameter: not a for
                                     statement's control variable }
            end;

   parrec = record
               typ: integer;       { its type; a functional one's
                                     result }
               isvar: boolean;
               kind: integer;      { 0 value, 1 variable, 2 procedural,
                                     3 functional }
               sub, nsub, subnw: integer;  { procedural: its own
                                             parameters, as a
                                             procedure's par, npar and
                                             nw }
               slot: integer;      { its frame address in the callee }
               cfirst: boolean;    { the first of a conformant array
                                     specification: its words are the
                                     address, then each dimension's
                                     bounds }
               name: integer;      { first character in parpool }
               len: integer;
               isconst: boolean;   { BP 7's const parameter }
               sym: integer        { its symbol: a type denoter may
                                     enter names between parameters }
            end;

   typrec = record
               form: typform;
               size: integer;      { bytes }
               base: integer;      { subrange: host; pointer: target;
                                     array: element; set: base type }
               idx: integer;       { array: index type }
               lo, hi: integer;    { enumeration, subrange, array index
                                     bounds }
               pk: boolean;        { array: its elements are bytes }
               packd: boolean;     { array, record: declared packed }
               fld: integer;       { record: its first field }
               cf: boolean;        { array: a conformant array schema;
                                     lo and hi are its index type's
                                     bounds }
               bnd, blev: integer; { conformant: the frame address and
                                     level of its low bound, the high
                                     one above }
               bnm, bl1, bl2: integer; { conformant: the bound
                                         identifiers' names in parpool,
                                         the high one after the low, and
                                         their lengths }
               { Turbo's object: its ancestor, the offset of its link
                 to its virtual-method table (-1 when it has none), the
                 table's label, its virtual methods, and a symbol to
                 name the table by in a unit }
               isobj: boolean;
               parent, vmtoff, vmtlab, nvirt, vmtsym: integer;
               openarr: boolean     { BP 7's open array: a conformant
                                      one indexed from 0 }
            end;

   fldrec = record
               name: integer;      { first character in parpool }
               len: integer;
               typ: integer;
               off: integer;       { byte offset in the record }
               istag: boolean;     { a variant part's tag field }
               next: integer;      { the next field of the record, or
                                     0 }
               { an object's method: its routine's symbol (0 for a
                 field), its slot in the virtual-method table (0 for a
                 static one), the object type that declared it }
               meth, virt, owner: integer;
               hidden: boolean     { BP 7's private, seen from another
                                     unit }
            end;

   setbits = array [0..255] of boolean;

   { a real constant: its IEEE 754 double as four 16-bit pieces, c0 the
     lowest; lab, its data label once the code generator has made one }
   realrec = record
                c0, c1, c2, c3: integer;
                lab: integer
             end;

   labrec = record
               num: integer;       { the label as written }
               lev: integer;       { the level of its block }
               alab: integer;      { its assembly label }
               seq: integer;       { the statement sequence it is in,
                                     once defined }
               defined: boolean
            end;
