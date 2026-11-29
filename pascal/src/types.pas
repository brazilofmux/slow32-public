
type
   symbol = (sident, snumber, sstring, splus, sminus, sstar, sslash,
             seql, sneq, slss, sleq, sgtr, sgeq,
             slparen, srparen, slbrack, srbrack, scomma, ssemicolon,
             scolon, sbecomes, speriod, sdotdot, sarrow,
             sand, sarray, sbegin, scase, sconst, sdiv, sdo, sdownto,
             selse, send, sfile, sfor, sfunction, sgoto, sif, sin, slabel,
             smod, snil, snot, sof, sor, spacked, sprocedure, sprogram,
             srecord, srepeat, sset, sthen, sto, stype, suntil, svar,
             swhile, swith, seof);

   kwname = packed array [1..9] of char;

   idclass = (cconst, ctype, cvar, cproc, cfunc, cstdproc, cstdfunc);

   typform = (fint, fbool, fchar);

   { a front-end operand: what the code generator is handed }
   itemmode = (mconst,   { val }
               mglob,    { a static variable: label adr }
               mlocal,   { a frame variable: level lev, offset adr }
               mind,     { an address in register r, plus adr }
               mreg);    { a value in register r }

   item = record
             mode: itemmode;
             typ: integer;
             val: integer;
             lev: integer;
             adr: integer;
             r: integer
          end;

   symrec = record
               name: integer;      { first character in pool }
               len: integer;
               cls: idclass;
               typ: integer;       { the type; a function's result }
               lev: integer;       { the level it is declared at }
               adr: integer;       { variable: offset or label; proc: label }
               val: integer;       { constant's value; std routine's code }
               isvarpar: boolean;  { a variable parameter: adr holds its address }
               npar: integer;      { procedure: number of parameters }
               par: integer;       { procedure: index of the first in pars }
               fwd: boolean        { procedure: declared forward, body to come }
            end;

   parrec = record
               typ: integer;
               isvar: boolean;
               name: integer;      { first character in parpool }
               len: integer
            end;

   typrec = record
               form: typform;
               size: integer
            end;

   labrec = record
               num: integer;       { the label as written }
               alab: integer;      { its assembly label }
               defined: boolean
            end;
