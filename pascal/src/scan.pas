
{ ---------------------------------------------------------------- errors }

procedure message(n: integer);
begin
   case n of
    1: write(output, 'unexpected end of file');
    2: write(output, 'identifier expected');
    3: write(output, 'integer too large');
    4: write(output, 'string not closed on its line');
    5: write(output, 'comment not closed');
    6: write(output, 'character not allowed here');
    7: write(output, 'identifier too long');
    8: write(output, 'string too long');
    9: write(output, 'too many identifiers');
   10: write(output, 'identifier declared twice in this block');
   11: write(output, 'identifier not declared');
   12: write(output, '";" expected');
   13: write(output, '"." expected');
   14: write(output, '":" expected');
   15: write(output, '":=" expected');
   16: write(output, '"(" expected');
   17: write(output, '")" expected');
   18: write(output, '"=" expected');
   19: write(output, '"then" expected');
   20: write(output, '"do" expected');
   21: write(output, '"to" or "downto" expected');
   22: write(output, '"of" expected');
   23: write(output, '"end" expected');
   24: write(output, '"until" expected');
   25: write(output, '"begin" expected');
   26: write(output, '"program" expected');
   27: write(output, 'type identifier expected');
   28: write(output, 'constant expected');
   29: write(output, 'types do not match');
   30: write(output, 'integer expression expected');
   31: write(output, 'boolean expression expected');
   32: write(output, 'not implemented yet');
   33: write(output, 'expression expected');
   34: write(output, 'variable expected');
   35: write(output, 'wrong number of parameters');
   36: write(output, 'a variable parameter takes a variable');
   37: write(output, 'expression too complex');
   38: write(output, 'label not declared');
   39: write(output, 'label defined twice');
   40: write(output, 'label declared but not defined');
   41: write(output, 'label must be 0 to 9999');
   42: write(output, 'too many labels');
   43: write(output, 'ordinal expression expected');
   44: write(output, 'division by zero');
   45: write(output, 'overflow in a constant expression');
   46: write(output, 'not a procedure');
   47: write(output, 'forward procedure has no body');
   48: write(output, 'blocks nested too deeply');
   49: write(output, 'too many types');
   50: write(output, 'too many parameters');
   51: write(output, 'too many characters in identifiers');
   52: write(output, 'control variable must be local to the block');
   53: write(output, 'value out of range');
   54: write(output, 'cannot be assigned to');
   55: write(output, 'parameter list repeated for a forward procedure');
   56: write(output, '"," or ")" expected');
   57: write(output, 'case constant repeated');
   58: write(output, 'not a function');
   59: write(output, 'label must be in this block');
   60: write(output, 'statement expected');
   61: write(output, 'ordinal type expected');
   62: write(output, 'index type too large');
   63: write(output, 'set elements must lie in 0..255');
   64: write(output, 'lower bound greater than upper bound');
   65: write(output, 'no such field');
   66: write(output, 'record expected');
   67: write(output, 'array expected');
   68: write(output, 'pointer expected');
   69: write(output, 'field declared twice');
   70: write(output, 'type too large');
   71: write(output, 'with statements nested too deeply');
   72: write(output, 'too many record fields');
   73: write(output, 'too many pointer types naming types not yet declared');
   74: write(output, 'an element of a packed structure cannot be a variable parameter');
   75: write(output, 'set expected');
   76: write(output, 'operator not allowed on this type');
   77: write(output, '"]" expected');
   78: write(output, '".." expected');
   79: write(output, 'a function returns a simple type or a pointer');
   80: write(output, 'digit expected');
   81: write(output, 'too many real constants');
   82: write(output, 'file expected');
   83: write(output, 'a text file expected');
   84: write(output, 'a file is passed as a variable parameter only');
   85: write(output, 'procedure or function not congruent with the parameter');
   86: write(output, 'too many parameters in one list');
   87: write(output, 'packed array expected');
   88: write(output, 'unpacked array expected');
   89: write(output, 'a string has at least one character');
   90: write(output, 'identifier used in its own definition');
   91: write(output, 'the control variable of a for statement is threatened');
   92: write(output, 'the tag constants must cover the tag type, once each');
   93: write(output, 'a number runs into what follows it');
   94: write(output, 'identifier used here before its declaration in this block');
   95: write(output, 'program parameter repeated');
   96: write(output, 'the function result is never assigned');
   97: write(output, 'goto into a statement that does not contain it');
   98: write(output, 'a file cannot be part of a file');
   99: write(output, 'internal error: a statement left registers in use');
  100: write(output, 'not conformable with the conformant array schema');
  101: write(output, 'the arrays of one conformant array specification must have one type');
  102: write(output, 'a conformant array is passed whole only to a variable parameter')
   end
end;

procedure error(n: integer);
begin
   errors := errors + 1;
   write(output, 'p7: line ', symline:1, ': ');
   message(n);
   writeln(output);
   goto 99
end;

{ --------------------------------------------------------------- scanner }

procedure nextch;
begin
   if atend then
      ch := ' '
   else if eof(src) then begin
      atend := true;
      ch := ' '
   end else if eoln(src) then begin
      readln(src);
      { a line is counted only if more follows: run-time libraries differ on
        whether a last line without a line end has one }
      if not eof(src) then lineno := lineno + 1;
      ch := ' '
   end else begin
      read(src, ch);
      if ord(ch) < ord(' ') then ch := ' '    { tabs and the like }
   end
end;

{ ---------------------------------------------------------- real numbers }

function newreal(a0, a1, a2, a3: integer): integer;
begin
   if realtop = realmax then error(81);
   realtop := realtop + 1;
   with reals[realtop] do begin
      c0 := a0;
      c1 := a1;
      c2 := a2;
      c3 := a3;
      lab := 0
   end;
   newreal := realtop
end;

{ the double nearest realdig[1..realnd] * 10^e10, negated if neg: its
  entry in reals.  Exact (one correctly rounded operation) for up to 15
  significant digits and a power of ten up to 22; otherwise within a few
  units in the last place. }
function realconst(neg: boolean; e10: integer): integer;
var
   v, p, m, f, l: real;
   i, first, n, e, ebits, h, l1, l0, c3: integer;
begin
   first := 1;
   while (first < realnd) and (realdig[first] = 0) do first := first + 1;
   n := realnd - first + 1;
   if n > 17 then begin
      e10 := e10 + n - 17;
      n := 17
   end;
   v := 0;
   for i := first to first + n - 1 do v := v * 10 + realdig[i];
   f := 0;
   ebits := 0;
   if v <> 0 then begin
      if n + e10 > 310 then
         ebits := 2047
      else if n + e10 >= -325 then begin
         p := 1;
         if abs(e10) <= 22 then begin
            for i := 1 to abs(e10) do p := p * 10;
            if e10 >= 0 then v := v * p else v := v / p
         end else if e10 > 0 then
            for i := 1 to e10 do v := v * 10
         else
            for i := 1 to -e10 do v := v / 10
      end else
         v := 0
   end;
   if (v <> 0) and (ebits = 0) then begin
      m := v;
      e := 0;
      while m >= 2 do begin
         m := m / 2;
         e := e + 1
      end;
      while m < 1 do begin
         m := m * 2;
         e := e - 1
      end;
      if e > 1023 then
         ebits := 2047
      else if e >= -1022 then begin
         ebits := e + 1023;
         f := (m - 1) * 4503599627370496.0       { 2^52 }
      end else begin
         { subnormal: v * 2^1074, an integer below 2^52 }
         f := v;
         for i := 1 to 1074 do f := f * 2
      end
   end;
   if ebits = 2047 then error(45);          { too large for a real }
   h := trunc(f / 4294967296.0);
   l := f - h * 4294967296.0;
   l1 := trunc(l / 65536.0);
   l0 := trunc(l - l1 * 65536.0);
   c3 := ebits * 16 + h div 65536;
   if neg then c3 := c3 + 32768;
   realconst := newreal(l0, l1, h mod 65536, c3)
end;

{ real constant i negated }
function realneg(i: integer): integer;
var
   c3: integer;
begin
   c3 := reals[i].c3;
   if c3 >= 32768 then c3 := c3 - 32768 else c3 := c3 + 32768;
   realneg := newreal(reals[i].c0, reals[i].c1, reals[i].c2, c3)
end;

{ the integer v as a real constant }
function realint(v: integer): integer;
var
   neg: boolean;
   k, i: integer;
   tmp: array [1..12] of integer;
begin
   neg := v < 0;
   v := abs(v);
   k := 0;
   repeat
      k := k + 1;
      tmp[k] := v mod 10;
      v := v div 10
   until v = 0;
   realnd := k;
   for i := 1 to k do realdig[i] := tmp[k + 1 - i];
   realint := realconst(neg, 0)
end;

{ After the opener: up to and past the closer, either kind (ISO 6.1.8). }
procedure skipcomment;
var
   done: boolean;
begin
   repeat
      if atend then error(5);
      if ch = '}' then
         done := true
      else if ch = '*' then begin
         nextch;
         done := ch = ')'
      end else begin
         nextch;
         done := false
      end
   until done;
   nextch
end;

procedure getsym;
var
   i, lo, hi, mid, d, startline, e10, ex: integer;
   key: kwname;
   done, isreal, eneg: boolean;
begin
   if pending then begin
      sy := pendsy;
      pending := false
   end else begin
      repeat
         { blanks }
         while (ch = ' ') and not atend do nextch;
         symline := lineno;
         done := true;
         if atend then
            sy := seof
         else if isletter[ch] then begin
            idlen := 0;
            while isletter[ch] or isdigit[ch] do begin
               if idlen = maxidlen then error(7);
               idlen := idlen + 1;
               idbuf[idlen] := lower[ch];
               nextch
            end;
            sy := sident;
            if idlen <= 9 then begin
               for i := 1 to 9 do
                  if i <= idlen then key[i] := idbuf[i] else key[i] := ' ';
               lo := 1;
               hi := nkw;
               while lo <= hi do begin
                  mid := (lo + hi) div 2;
                  if kw[mid] = key then begin
                     sy := kwsy[mid];
                     lo := hi + 1
                  end else if kw[mid] < key then
                     lo := mid + 1
                  else
                     hi := mid - 1
               end
            end
         end else if isdigit[ch] then begin
            realnd := 0;
            while isdigit[ch] do begin
               if realnd = maxidlen then error(3);
               realnd := realnd + 1;
               realdig[realnd] := ord(ch) - ord('0');
               nextch
            end;
            isreal := false;
            e10 := 0;
            if ch = '.' then begin
               nextch;
               if ch = '.' then begin
                  nextch;
                  pending := true;
                  pendsy := sdotdot
               end else if ch = ')' then begin
                  nextch;
                  pending := true;
                  pendsy := srbrack
               end else begin
                  if not isdigit[ch] then error(80);
                  isreal := true;
                  while isdigit[ch] do begin
                     if realnd = maxidlen then error(3);
                     realnd := realnd + 1;
                     realdig[realnd] := ord(ch) - ord('0');
                     e10 := e10 - 1;
                     nextch
                  end
               end
            end;
            if (ch = 'e') or (ch = 'E') then begin
               isreal := true;
               nextch;
               eneg := ch = '-';
               if (ch = '+') or (ch = '-') then nextch;
               if not isdigit[ch] then error(80);
               ex := 0;
               while isdigit[ch] do begin
                  if ex < 10000 then ex := ex * 10 + ord(ch) - ord('0');
                  nextch
               end;
               if eneg then e10 := e10 - ex else e10 := e10 + ex
            end;
            if not pending then
               if isletter[ch] then error(93);
            if isreal then begin
               sy := srealnum;
               rval := realconst(false, e10)
            end else begin
               ival := 0;
               for i := 1 to realnd do begin
                  d := realdig[i];
                  if ival > (maxint - d) div 10 then error(3);
                  ival := ival * 10 + d
               end;
               sy := snumber
            end
         end else if ch = '''' then begin
            strlen := 0;
            startline := lineno;
            nextch;
            repeat
               if atend or (lineno <> startline) then error(4);
               if ch = '''' then begin
                  nextch;
                  if ch = '''' then begin
                     if strlen = strmax then error(8);
                     strlen := strlen + 1;
                     strbuf[strlen] := '''';
                     nextch;
                     done := false
                  end else
                     done := true
               end else begin
                  if strlen = strmax then error(8);
                  strlen := strlen + 1;
                  strbuf[strlen] := ch;
                  nextch;
                  done := false
               end
            until done;
            if strlen = 0 then error(89);
            sy := sstring
         end else if ch = '{' then begin
            nextch;
            skipcomment;
            done := false
         end else begin
            sy := seof;
            if ch = '+' then begin sy := splus; nextch end
            else if ch = '-' then begin sy := sminus; nextch end
            else if ch = '*' then begin sy := sstar; nextch end
            else if ch = '/' then begin sy := sslash; nextch end
            else if ch = '=' then begin sy := seql; nextch end
            else if ch = ',' then begin sy := scomma; nextch end
            else if ch = ';' then begin sy := ssemicolon; nextch end
            else if ch = '^' then begin sy := sarrow; nextch end
            else if ch = '@' then begin sy := sarrow; nextch end
            else if ch = '[' then begin sy := slbrack; nextch end
            else if ch = ']' then begin sy := srbrack; nextch end
            else if ch = ')' then begin sy := srparen; nextch end
            else if ch = '<' then begin
               nextch;
               sy := slss;
               if ch = '=' then begin sy := sleq; nextch end
               else if ch = '>' then begin sy := sneq; nextch end
            end else if ch = '>' then begin
               nextch;
               sy := sgtr;
               if ch = '=' then begin sy := sgeq; nextch end
            end else if ch = ':' then begin
               nextch;
               sy := scolon;
               if ch = '=' then begin sy := sbecomes; nextch end
            end else if ch = '.' then begin
               nextch;
               sy := speriod;
               if ch = '.' then begin sy := sdotdot; nextch end
               else if ch = ')' then begin sy := srbrack; nextch end
            end else if ch = '(' then begin
               nextch;
               sy := slparen;
               if ch = '.' then begin sy := slbrack; nextch end
               else if ch = '*' then begin
                  nextch;
                  skipcomment;
                  done := false
               end
            end else
               error(6)
         end
      until done
   end
end;

{ ---------------------------------------------------------- symbol table }

function samename(i: integer): boolean;
var
   k, p: integer;
   same: boolean;
begin
   same := syms[i].len = idlen;
   if same then begin
      p := syms[i].name;
      k := 1;
      while same and (k <= idlen) do begin
         same := pool[p + k - 1] = idbuf[k];
         k := k + 1
      end
   end;
   samename := same
end;

{ the innermost declaration of the identifier in idbuf, or 0 }
function lookup: integer;
var
   i, found: integer;
begin
   found := 0;
   i := symtop;
   while (i > 0) and (found = 0) do
      if samename(i) then found := i else i := i - 1;
   lookup := found
end;

{ the identifier in idbuf, declared in the innermost scope }
function enter(c: idclass): integer;
var
   i, k: integer;
begin
   for i := scopesym[scopetop] to symtop do
      if samename(i) then error(10);
   i := lookup;     { an outer one of the name, already used in this block? }
   if i > 0 then
      if syms[i].usedid = scopeid[scopetop] then error(94);
   if symtop = symmax then error(9);
   if pooltop + idlen > poolmax then error(51);
   symtop := symtop + 1;
   with syms[symtop] do begin
      name := pooltop + 1;
      len := idlen;
      for k := 1 to idlen do pool[pooltop + k] := idbuf[k];
      cls := c;
      typ := 0;
      lev := level;
      adr := 0;
      val := 0;
      isvarpar := false;
      npar := 0;
      nw := 0;
      par := 0;
      fwd := false;
      isformal := false;
      threat := false;
      resset := false;
      usedid := 0
   end;
   pooltop := pooltop + idlen;
   enter := symtop
end;

procedure openscope;
begin
   if scopetop = scopemax then error(48);
   scopetop := scopetop + 1;
   scopesym[scopetop] := symtop + 1;
   scopepool[scopetop] := pooltop;
   scopelab[scopetop] := labtop + 1;
   scopeserial := scopeserial + 1;
   scopeid[scopetop] := scopeserial
end;

procedure closescope;
begin
   symtop := scopesym[scopetop] - 1;
   pooltop := scopepool[scopetop];
   labtop := scopelab[scopetop] - 1;
   scopetop := scopetop - 1
end;

function newtype(f: typform; s: integer): integer;
begin
   if typtop = typmax then error(49);
   typtop := typtop + 1;
   with typs[typtop] do begin
      form := f;
      size := s;
      base := 0;
      idx := 0;
      lo := 0;
      hi := 0;
      pk := false;
      packd := false;
      fld := 0;
      cf := false;
      bnd := 0;
      blev := 0;
      bnm := 0;
      bl1 := 0;
      bl2 := 0
   end;
   newtype := typtop
end;

{ the label numbered n declared in the innermost scope, or 0 }
function findlab(n: integer): integer;
var
   i, found: integer;
begin
   found := 0;
   for i := scopelab[scopetop] to labtop do
      if labs[i].num = n then found := i;
   findlab := found
end;

{ ----------------------------------------------------------- initialising }

procedure setkw(i: integer; k: kwname; s: symbol);
begin
   kw[i] := k;
   kwsy[i] := s
end;

{ a required identifier, from its name padded to nine characters }
function stdid(k: kwname; c: idclass): integer;
var
   i: integer;
begin
   idlen := 0;
   for i := 1 to 9 do
      if k[i] <> ' ' then begin
         idlen := idlen + 1;
         idbuf[idlen] := k[i]
      end;
   stdid := enter(c)
end;

procedure initscanner;
var
   ups, lows: packed array [1..26] of char;
   digs: packed array [1..10] of char;
   c: char;
   i: integer;
begin
   ups := 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';
   lows := 'abcdefghijklmnopqrstuvwxyz';
   digs := '0123456789';
   for c := chr(0) to chr(255) do begin
      lower[c] := c;
      isletter[c] := false;
      isdigit[c] := false
   end;
   for i := 1 to 26 do begin
      lower[ups[i]] := lows[i];
      isletter[ups[i]] := true;
      isletter[lows[i]] := true
   end;
   for i := 1 to 10 do isdigit[digs[i]] := true;
   setkw(1, 'and      ', sand);
   setkw(2, 'array    ', sarray);
   setkw(3, 'begin    ', sbegin);
   setkw(4, 'case     ', scase);
   setkw(5, 'const    ', sconst);
   setkw(6, 'div      ', sdiv);
   setkw(7, 'do       ', sdo);
   setkw(8, 'downto   ', sdownto);
   setkw(9, 'else     ', selse);
   setkw(10, 'end      ', send);
   setkw(11, 'file     ', sfile);
   setkw(12, 'for      ', sfor);
   setkw(13, 'function ', sfunction);
   setkw(14, 'goto     ', sgoto);
   setkw(15, 'if       ', sif);
   setkw(16, 'in       ', sin);
   setkw(17, 'label    ', slabel);
   setkw(18, 'mod      ', smod);
   setkw(19, 'nil      ', snil);
   setkw(20, 'not      ', snot);
   setkw(21, 'of       ', sof);
   setkw(22, 'or       ', sor);
   setkw(23, 'packed   ', spacked);
   setkw(24, 'procedure', sprocedure);
   setkw(25, 'program  ', sprogram);
   setkw(26, 'record   ', srecord);
   setkw(27, 'repeat   ', srepeat);
   setkw(28, 'set      ', sset);
   setkw(29, 'then     ', sthen);
   setkw(30, 'to       ', sto);
   setkw(31, 'type     ', stype);
   setkw(32, 'until    ', suntil);
   setkw(33, 'var      ', svar);
   setkw(34, 'while    ', swhile);
   setkw(35, 'with     ', swith);
   lineno := 1;
   symline := 1;
   atend := false;
   pending := false;
   ch := ' ';
   pooltop := 0;
   symtop := 0;
   scopetop := 0;
   partop := 0;
   parpooltop := 0;
   casetop := 0;
   fldtop := 0;
   fwdtop := 0;
   withtop := 0;
   realtop := 0;
   pptop := 0;
   fortop := 0;
   scopeserial := 0;
   seqtop := 0;
   curseq := 0;
   stmtdepth := 0;
   pendtop := 0;
   lastvar := 0;
   intypepart := false;
   typtop := 0;
   labtop := 0;
   level := 0;
   errors := 0
end;

{ ------------------------------------------------------------------ types }

{ the type a subrange is of; any other type itself }
function host(t: integer): integer;
begin
   if typs[t].form = fsubr then host := typs[t].base else host := t
end;

function isordinal(t: integer): boolean;
begin
   isordinal := typs[host(t)].form in [fint, fbool, fchar, fenum]
end;

{ held in a word, loaded and stored whole: ordinals and pointers }
function isscalar(t: integer): boolean;
begin
   isscalar := typs[t].form in [fint, fbool, fchar, fenum, fsubr, fpointer, freal]
end;

{ the bounds of an ordinal type other than integer }
procedure bounds(t: integer; var lo, hi: integer);
begin
   if typs[t].form = fint then error(62);
   if typs[t].form = fbool then begin lo := 0; hi := 1 end
   else if typs[t].form = fchar then begin lo := 0; hi := 255 end
   else begin
      lo := typs[t].lo;
      hi := typs[t].hi
   end
end;

{ fits in a byte, as an element of a packed array }
function bytesized(t: integer): boolean;
begin
   if typs[t].form in [fbool, fchar] then bytesized := true
   else if typs[t].form = fenum then bytesized := typs[t].hi <= 255
   else if typs[t].form = fsubr then
      bytesized := (typs[t].lo >= 0) and (typs[t].hi <= 255)
   else bytesized := false
end;

function isfile(t: integer): boolean;
begin
   isfile := typs[t].form = ffile
end;

{ a file, or a structure with a file in it }
function hasfile(t: integer): boolean;
var
   f: integer;
   h: boolean;
begin
   if typs[t].form = ffile then hasfile := true
   else if typs[t].form = farray then hasfile := hasfile(typs[t].base)
   else if typs[t].form = frecord then begin
      h := false;
      f := typs[t].fld;
      while f <> 0 do begin
         if hasfile(flds[f].typ) then h := true;
         f := flds[f].next
      end;
      hasfile := h
   end else
      hasfile := false
end;

function istext(t: integer): boolean;
begin
   istext := (typs[t].form = ffile) and (typs[t].lo = 1)
end;

{ a string type: packed array [1..n] of char, n > 1 }
function isstring(t: integer): boolean;
begin
   isstring := false;
   if (typs[t].form = farray) and not typs[t].cf then
      if typs[t].pk and (typs[t].base = tchar) then
         if typs[typs[t].idx].form = fsubr then
            if typs[typs[t].idx].base = tint then
               isstring := (typs[t].lo = 1) and (typs[t].hi > 1)
end;

{ the type of a string constant of n characters }
function strtype(n: integer): integer;
var
   t, ix: integer;
begin
   if strtypes[n] = 0 then begin
      ix := newtype(fsubr, 4);
      typs[ix].base := tint;
      typs[ix].lo := 1;
      typs[ix].hi := n;
      t := newtype(farray, n);
      typs[t].base := tchar;
      typs[t].idx := ix;
      typs[t].lo := 1;
      typs[t].hi := n;
      typs[t].pk := true;
      typs[t].packd := true;
      strtypes[n] := t
   end;
   strtype := strtypes[n]
end;

{ set of the host type h }
function setof(h: integer): integer;
var
   t: integer;
begin
   if settypes[h] = 0 then begin
      t := newtype(fset, 32);
      typs[t].base := h;
      settypes[h] := t
   end;
   setof := settypes[h]
end;

{ two types an operator may take together }
function compatible(a, b: integer): boolean;
var
   c: boolean;
begin
   c := host(a) = host(b);
   if not c then
      c := ((host(a) = tint) and (b = treal)) or ((a = treal) and (host(b) = tint));
   if not c then
      if (typs[a].form = fset) and (typs[b].form = fset) then
         c := (a = tempty) or (b = tempty) or
              (host(typs[a].base) = host(typs[b].base))
      else if (typs[a].form = fpointer) and (typs[b].form = fpointer) then
         c := (a = tnil) or (b = tnil)
      else if isstring(a) and isstring(b) then
         c := typs[a].hi = typs[b].hi;
   compatible := c
end;
