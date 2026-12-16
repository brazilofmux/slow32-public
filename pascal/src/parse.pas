
{ ------------------------------------------------------------- parser }

procedure expect(s: symbol; n: integer);
begin
   if sy = s then getsym else error(n)
end;

procedure needident;
begin
   if sy <> sident then error(2)
end;

function isdirective(k: kwname): boolean;
var
   i: integer;
   same: boolean;
begin
   same := (sy = sident) and (idlen <= 9);
   for i := 1 to 9 do
      if same then
         if i <= idlen then same := idbuf[i] = k[i]
         else same := k[i] = ' ';
   isdirective := same
end;

procedure mkconst(var x: item; t, v: integer);
begin
   x.mode := mconst;
   x.typ := t;
   x.val := v;
   x.lev := 0;
   x.adr := 0;
   x.r := 0;
   x.pk := false
end;

{ ------------------------------------------- Turbo Pascal's integers }

{ the room a component of n bytes takes: Turbo packs records and
  arrays to the byte }
function room(n: integer): integer;
begin
   if turbo then room := n else room := galign(n)
end;

{ the smallest of shortint, byte, integer, word and longint holding
  lo..hi }
function stdint(lo, hi: integer): integer;
begin
   if (lo >= -128) and (hi <= 127) then stdint := tshort
   else if (lo >= 0) and (hi <= 255) then stdint := tbyte
   else if (lo >= -32768) and (hi <= 32767) then stdint := tint16
   else if (lo >= 0) and (hi <= 65535) then stdint := tword
   else stdint := tint
end;

{ the values operand x may have, as Turbo sees them: a constant its
  own, anything else all of its standard integer type's }
procedure irange(var x: item; var lo, hi: integer);
var
   t: integer;
begin
   if x.mode = mconst then begin
      lo := x.val;
      hi := x.val
   end else begin
      t := x.typ;
      if typs[t].form <> fint then t := stdint(typs[t].lo, typs[t].hi);
      lo := typs[t].lo;
      hi := typs[t].hi
   end
end;

{ the type an operation on lo..hi is done in: the smallest of integer,
  word and longint holding them (bytes and shortints are worked as
  integers) }
function worktype(lo, hi: integer): integer;
begin
   if (lo >= -32768) and (hi <= 32767) then worktype := tint16
   else if (lo >= 0) and (hi <= 65535) then worktype := tword
   else worktype := tint
end;

{ x op y's type, held to TP 5.5: what holds both operands }
function arithtype(var x, y: item): integer;
var
   lo, hi, l2, h2: integer;
begin
   irange(x, lo, hi);
   irange(y, l2, h2);
   if l2 < lo then lo := l2;
   if h2 > hi then hi := h2;
   arithtype := worktype(lo, hi)
end;

{ x's own standard type, for what Turbo does in it unwidened: not,
  succ, pred }
function owntype(var x: item): integer;
var
   lo, hi: integer;
begin
   irange(x, lo, hi);
   owntype := stdint(lo, hi)
end;

{ a lone operand's: op x }
function unitype(var x: item): integer;
var
   lo, hi: integer;
begin
   irange(x, lo, hi);
   unitype := worktype(lo, hi)
end;

{ -------------------------------------------- Turbo Pascal's strings }

{ string[n], made once for each n }
function tpstr(n: integer): integer;
var
   t: integer;
begin
   if tpstrs[n] = 0 then begin
      t := newtype(fstr, n + 1);
      typs[t].base := tchar;
      typs[t].lo := 0;
      typs[t].hi := n;
      tpstrs[n] := t
   end;
   tpstr := tpstrs[n]
end;

function istp(t: integer): boolean;
begin
   istp := typs[t].form = fstr
end;

{ what Turbo takes as a string: a string, a char, a packed array of
  char (a literal among them) }
function strish(var x: item): boolean;
begin
   strish := istp(x.typ) or isstring(x.typ) or (host(x.typ) = tchar)
end;

{ x made a Turbo string: a char or a char array copied into a
  temporary }
procedure tostr(var x: item);
var
   t: item;
begin
   if istp(x.typ) then
   else if host(x.typ) = tchar then begin
      gload(x);
      gstrchar(x, t);
      x := t;
      x.typ := tpstr(255)
   end else if isstring(x.typ) then begin
      { BP 7: a zero-based one up to its #0 (all of it with none, as TP
        5.5 has it) }
      if turbo and (typs[x.typ].lo = 0) then
         gstrarr(x, t, -strcount(x.typ))
      else
         gstrarr(x, t, strcount(x.typ));
      x := t;
      x.typ := tpstr(255)
   end else
      error(29)
end;

{ BP 7's PChar: a pointer to char, in Turbo mode }
function ischarptr(t: integer): boolean;
begin
   ischarptr := false;
   if turbo then
      if typs[t].form = fpointer then ischarptr := typs[t].base = tchar
end;

{ x made a PChar, where one is wanted ($X+): a string literal (which
  ends with a #0) or a character, a zero-based char array, by their
  address; anything else is left to the type check }
procedure topchar(var x: item);
begin
   if (x.mode = mconst) and (x.typ = tchar) or
      (x.typ = tpstrs[0]) then begin
      { a character, or the empty string: a literal of it }
      strlen := 1;
      if x.typ = tchar then strbuf[1] := gcharof(x.val)
      else strbuf[1] := chr(0);
      gfreeval(x);
      gstrlit(x);
      gaddr(x);
      x.typ := tpchar
   end else if isstring(x.typ) and
           ((typs[x.typ].lo = 0) or x.novar) then begin
      gaddr(x);
      x.typ := tpchar
   end
end;

{ the current identifier, which must be declared }
function declared: integer;
var
   s, i, u: integer;
begin
   needident;
   s := lookup;
   if turbo and (s = 0) and (idlen = 6) then
      if (idbuf[1] = 's') and (idbuf[2] = 'y') and (idbuf[3] = 's') and
         (idbuf[4] = 't') and (idbuf[5] = 'e') and (idbuf[6] = 'm')
      then begin
         { Turbo's System.name: a standard identifier }
         getsym;
         if sy <> speriod then error(13);
         getsym;
         needident;
         { the standard one, whatever the program has of the name }
         for i := 1 to stdtop do
            if samename(i) then s := i
      end;
   if s = 0 then error(11);
   if syms[s].cls = cpc then error(123);
   if syms[s].cls = cunit then begin
      { Turbo's unit.name: the name as the unit's interface has it }
      u := syms[s].val;
      getsym;
      if sy <> speriod then error(13);
      getsym;
      needident;
      s := 0;
      for i := ufirst[u] to ulast[u] do
         if samename(i) then s := i;
      if s = 0 then begin
         { Dos.Registers: no export, but the PC's }
         s := lookup;
         if s > 0 then
            if syms[s].cls = cpc then error(123);
         error(11)
      end
   end;
   if s < scopesym[scopetop] then syms[s].usedid := scopeid[scopetop];
   declared := s
end;


{ a constant: [sign] (unsigned number or constant identifier), or a
  character string of length one }
procedure expression(var x: item); forward;

procedure simpleexpr(var x: item); forward;

procedure isoconstant(var t, v: integer); forward;

{ a constant: in Turbo mode any constant expression but a string; full
  (relations too) in a const part, simple elsewhere, where an = or a
  .. may follow (set of 0..15 = [...]) }
procedure constexpr(full: boolean; var t, v: integer); forward;

{ Turbo's string constant: strings, characters, string and character
  constants and chr(n), joined by + }
procedure cstrexpr(var t, v: integer);
var
   s, i, n, top: integer;
   more: boolean;
   ct, cv: integer;
begin
   { the characters gathered at the pool's top }
   top := parpooltop;
   n := 0;
   more := true;
   while more do begin
      if sy = sstring then begin
         if top + n + strlen > poolmax then error(51);
         for i := 1 to strlen do parpool[top + n + i] := strbuf[i];
         n := n + strlen;
         getsym
      end else begin
         needident;
         s := lookup;
         if s = 0 then error(11);
         if (syms[s].cls = cstdfunc) and (syms[s].val = 5) then begin
            { chr(n) }
            getsym;
            expect(slparen, 16);
            constexpr(true, ct, cv);
            if host(ct) <> tint then error(30);
            if (cv < 0) or (cv > 255) then error(3);
            expect(srparen, 17);
            if top + n + 1 > poolmax then error(51);
            n := n + 1;
            parpool[top + n] := gcharof(cv)
         end else begin
            s := declared;
            if syms[s].cls <> cconst then error(28);
            ct := syms[s].typ;
            if top + n + 256 > poolmax then error(51);
            if host(ct) = tchar then begin
               n := n + 1;
               parpool[top + n] := gcharof(syms[s].val)
            end else if istp(ct) then
               { the empty string }
            else begin
               if not isstring(ct) then error(29);
               for i := 1 to typs[ct].hi do
                  parpool[top + n + i] := parpool[syms[s].val + i - 1];
               n := n + typs[ct].hi
            end;
            getsym
         end
      end;
      if n > 255 then n := 255;   { Turbo cuts a joined constant }
      more := sy = splus;
      if more then getsym
   end;
   if n = 0 then begin
      t := tpstr(0);
      v := 0
   end else if n = 1 then begin
      t := tchar;
      v := gchar(parpool[top + 1])
   end else begin
      t := strtype(n);
      v := top + 1;
      parpooltop := top + n
   end
end;

{ Turbo's set constant, [a, b..c]: its bits kept in the pool, 32
  characters of 8 }
procedure csetexpr(var t, v: integer);
var
   bits: setbits;
   el, lo, hi, et, k, j, b: integer;
   more: boolean;
begin
   for k := 0 to setmax do bits[k] := false;
   el := 0;
   expect(slbrack, 16);
   if sy <> srbrack then
      repeat
         constexpr(false, et, lo);
         if not isordinal(et) then error(43);
         if el = 0 then el := host(et)
         else if host(et) <> el then error(29);
         hi := lo;
         if sy = sdotdot then begin
            getsym;
            constexpr(false, et, hi);
            if host(et) <> el then error(29)
         end;
         if hi >= lo then begin
            if (lo < 0) or (hi > setmax) then error(63);
            for k := lo to hi do bits[k] := true
         end;
         more := sy = scomma;
         if more then getsym
      until not more;
   expect(srbrack, 77);
   if parpooltop + 32 > poolmax then error(51);
   for j := 0 to 31 do begin
      b := 0;
      for k := 7 downto 0 do begin
         b := b * 2;
         if bits[j * 8 + k] then b := b + 1
      end;
      parpool[parpooltop + 1 + j] := chr(b)
   end;
   v := parpooltop + 1;
   parpooltop := parpooltop + 32;
   if el = 0 then t := tempty else t := setof(el)
end;

{ whether the identifier at hand is a constant that starts a Turbo
  string constant: a string or character one, or chr }
function strstart: boolean;
var
   s: integer;
   r: boolean;
begin
   r := false;
   s := lookup;
   if s > 0 then
      if (syms[s].cls = cstdfunc) and (syms[s].val = 5) then
         r := true
      else if (syms[s].cls = cconst) and (syms[s].typ > 0) then
         r := isstring(syms[s].typ) or istp(syms[s].typ) or
              (host(syms[s].typ) = tchar);
   strstart := r
end;

procedure constexpr;
var
   s: integer;
   str: boolean;
   x: item;
begin
   str := sy = sstring;
   if turbo and (sy = sident) then begin
      s := lookup;
      if s > 0 then
         if syms[s].typ > 0 then
            str := (syms[s].cls = cconst) and isstring(syms[s].typ)
   end;
   if turbo and full and ((sy = sstring) or
                          (sy = sident) and strstart) then
      cstrexpr(t, v)
   else if turbo and full and (sy = slbrack) then
      csetexpr(t, v)
   else if turbo and not str then begin
      if full then expression(x) else simpleexpr(x);
      if x.mode <> mconst then error(28);
      t := x.typ;
      v := x.val
   end else
      isoconstant(t, v)
end;

procedure constant(var t, v: integer);
begin
   constexpr(false, t, v)
end;

{ ISO 7185's constant: a number, a named constant, or a string, signed
  if a number }
procedure isoconstant;
var
   signed, neg: boolean;
   s, i: integer;
begin
   signed := (sy = splus) or (sy = sminus);
   neg := sy = sminus;
   if signed then getsym;
   if sy = snumber then begin
      t := tint;
      v := ival;
      getsym
   end else if sy = srealnum then begin
      t := treal;
      v := gcreal(false, realexp);
      getsym
   end else if sy = sident then begin
      s := declared;
      if syms[s].cls <> cconst then error(28);
      if syms[s].typ = 0 then error(90);
      t := syms[s].typ;
      v := syms[s].val;
      getsym
   end else if (sy = sstring) and not signed then begin
      if strlen = 0 then begin
         t := tpstr(0);           { Turbo's empty string }
         v := 0
      end else if strlen = 1 then begin
         t := tchar;
         v := gchar(strbuf[1])
      end else begin
         { a string constant: its characters kept in parpool }
         t := strtype(strlen);
         if parpooltop + strlen > poolmax then error(51);
         for i := 1 to strlen do parpool[parpooltop + i] := strbuf[i];
         v := parpooltop + 1;
         parpooltop := parpooltop + strlen
      end;
      getsym
   end else
      error(28);
   if signed then
      if t = treal then begin
         if neg then v := gcrealneg(v)
      end else begin
         if host(t) <> tint then error(30);
         if neg then v := -v
      end
end;

{ the name in idbuf, kept in parpool; its first character }
function keepname: integer;
var
   k: integer;
begin
   if parpooltop + idlen > poolmax then error(51);
   for k := 1 to idlen do parpool[parpooltop + k] := idbuf[k];
   keepname := parpooltop + 1;
   parpooltop := parpooltop + idlen
end;

{ the field of record type t named in idbuf, or 0 }
function findfield(t: integer): integer;
var
   f, k, found: integer;
   same: boolean;
begin
   found := 0;
   f := typs[t].fld;
   while (f <> 0) and (found = 0) do begin
      same := flds[f].len = idlen;
      k := 1;
      while same and (k <= idlen) do begin
         same := parpool[flds[f].name + k - 1] = idbuf[k];
         k := k + 1
      end;
      if same and not flds[f].hidden then found := f
      else f := flds[f].next
   end;
   findfield := found
end;

function typeden: integer; forward;

procedure formals(s: integer; isfunc: boolean); forward;

{ fields of record rec from offset off; last is the field to link
  after }
procedure fieldlist(rec: integer; var off, last: integer);
var
   first, lastf, f, t, k, start, maxoff, tagt, v, vt, lo, hi: integer;
   more, done: boolean;
   tagname: packed array [1..maxidlen] of char;
   taglen: integer;

   procedure addfield(t: integer);
   begin
      if findfield(rec) <> 0 then error(69);
      if fldtop = fldmax then error(72);
      fldtop := fldtop + 1;
      flds[fldtop].name := keepname;
      flds[fldtop].len := idlen;
      flds[fldtop].typ := t;
      flds[fldtop].off := 0;
      flds[fldtop].istag := false;
      flds[fldtop].next := 0;
      flds[fldtop].meth := 0;
      flds[fldtop].virt := 0;
      flds[fldtop].owner := 0;
      flds[fldtop].hidden := false;
      if last = 0 then typs[rec].fld := fldtop
      else flds[last].next := fldtop;
      last := fldtop
   end;

begin
   { the fixed part }
   more := sy = sident;
   while more do begin
      first := fldtop + 1;
      needident;
      addfield(0);
      getsym;
      while sy = scomma do begin
         getsym;
         needident;
         addfield(0);
         getsym
      end;
      expect(scolon, 14);
      lastf := fldtop;           { a nested record's fields come after }
      t := typeden;
      for f := first to lastf do begin
         flds[f].typ := t;
         flds[f].off := off;
         off := off + room(typs[t].size)
      end;
      more := false;
      if sy = ssemicolon then begin
         getsym;
         more := sy = sident
      end
   end;
   { the variant part }
   if sy = scase then begin
      getsym;
      needident;
      tagname := idbuf;
      taglen := idlen;
      getsym;
      if sy = scolon then begin
         getsym;
         tagt := typeden;
         for k := 1 to maxidlen do idbuf[k] := tagname[k];
         idlen := taglen;
         addfield(tagt);
         flds[last].off := off;
         flds[last].istag := true;
         off := off + room(typs[tagt].size)
      end else begin
         for k := 1 to maxidlen do idbuf[k] := tagname[k];
         idlen := taglen;
         k := lookup;
         if k = 0 then error(11);
         if syms[k].cls <> ctype then error(27);
         tagt := syms[k].typ
      end;
      if not isordinal(tagt) then error(61);
      { Turbo: the labels need not cover the tag type (case integer
        of 0: ...; 1: ...) }
      if (host(tagt) = tint) and not turbo then
         if typs[tagt].form <> fsubr then error(92);
      if typs[tagt].form = fint then begin
         lo := typs[tagt].lo;
         hi := typs[tagt].hi
      end else
         bounds(tagt, lo, hi);
      expect(sof, 22);
      start := off;
      maxoff := off;
      first := casetop + 1;
      repeat
         repeat
            constant(vt, v);
            if not isordinal(vt) then error(29);
            if not compatible(vt, tagt) then error(29);
            if (v < lo) or (v > hi) then error(53);
            for k := first to casetop do
               if (casev[k] = v) and not turbo then error(92);
            if casetop = casemax then error(133);
            casetop := casetop + 1;
            casev[casetop] := v;
            done := sy <> scomma;
            if not done then getsym
         until done;
         expect(scolon, 14);
         expect(slparen, 16);
         off := start;
         fieldlist(rec, off, last);
         if off > maxoff then maxoff := off;
         expect(srparen, 17);
         more := false;
         if sy = ssemicolon then begin
            getsym;
            more := (sy <> send) and (sy <> srparen)
         end
      until not more;
      if not turbo then begin
         { hi - lo cannot overflow unless the bounds' signs differ }
         if lo < 0 then
            if hi > maxint + lo then error(92);
         if casetop - first <> hi - lo then error(92)
      end;
      casetop := first - 1;
      off := maxoff
   end
end;

{ a subrange lo..hi, its lower bound's first symbol current }
function subrange: integer;
var
   t1, t2, lo, hi, t: integer;
begin
   constant(t1, lo);
   expect(sdotdot, 78);
   constant(t2, hi);
   if host(t1) <> host(t2) then error(29);
   if not isordinal(t1) then error(61);
   if lo > hi then error(64);
   if not turbo then t := newtype(fsubr, scalarsize)
   else if host(t1) = tint then
      t := newtype(fsubr, typs[stdint(lo, hi)].size)
   else
      t := newtype(fsubr, typs[host(t1)].size);
   typs[t].base := host(t1);
   typs[t].lo := lo;
   typs[t].hi := hi;
   subrange := t
end;

{ an ordinal type for an index or a set: its bounds }
function ordtype(var lo, hi: integer): integer;
var
   t: integer;
begin
   t := typeden;
   if not isordinal(t) then error(61);
   bounds(t, lo, hi);
   ordtype := t
end;

{ array [the index types, from the current one] of t }
function arraytype(pk: boolean): integer;
var
   ix, lo, hi, el, t, n: integer;
begin
   ix := ordtype(lo, hi);
   if sy = scomma then begin
      getsym;
      el := arraytype(pk)
   end else begin
      expect(srbrack, 77);
      expect(sof, 22);
      el := typeden
   end;
   t := newtype(farray, 0);
   typs[t].idx := ix;
   typs[t].base := el;
   typs[t].lo := lo;
   typs[t].hi := hi;
   typs[t].pk := pk and bytesized(el);
   typs[t].packd := pk;
   if typs[t].pk then n := 1 else n := room(typs[el].size);
   { hi - lo cannot overflow unless the bounds' signs differ }
   if lo < 0 then
      if hi > 0 then
         if hi > 16777216 + lo then error(70);
   if hi - lo >= 16777216 div n then error(70);
   typs[t].size := (hi - lo + 1) * n;
   arraytype := t
end;

{ s is an export of the unit whose interface is being declared: its
  place among the unit's exports, by which a target may name it }
procedure unitexport(s: integer);
begin
   syms[s].unit := declunit;
   uexports[declunit] := uexports[declunit] + 1;
   syms[s].uord := uexports[declunit]
end;

{ ------------------------------------------------- Turbo's objects }

function congruent(a, na, b, nb: integer): boolean; forward;

{ the next entry of object type t's list (after last): name in idbuf }
procedure objentry(t: integer; var last: integer);
begin
   if fldtop = fldmax then error(72);
   fldtop := fldtop + 1;
   flds[fldtop].name := keepname;
   flds[fldtop].len := idlen;
   flds[fldtop].typ := 0;
   flds[fldtop].off := 0;
   flds[fldtop].istag := false;
   flds[fldtop].next := 0;
   flds[fldtop].meth := 0;
   flds[fldtop].virt := 0;
   flds[fldtop].owner := t;
   flds[fldtop].hidden := false;
   if last = 0 then typs[t].fld := fldtop
   else flds[last].next := fldtop;
   last := fldtop
end;

{ a method's heading in object type t: its routine, named t.name (which
  no identifier can be), Self its first parameter; an override takes
  the inherited method's place and slot }
procedure methodhead(t: integer; var off, last: integer);
var
   kind: symbol;
   s, f, k, n, ln, svlen: integer;
   v: boolean;
   nm, sv: packed array [1..maxidlen] of char;
begin
   kind := sy;
   getsym;
   needident;
   ln := idlen;
   for k := 1 to idlen do nm[k] := idbuf[k];
   n := syms[deftype].len;
   if n + 1 + ln > maxidlen then error(7);
   for k := 1 to n do idbuf[k] := pool[syms[deftype].name + k - 1];
   idbuf[n + 1] := '.';
   for k := 1 to ln do idbuf[n + 1 + k] := nm[k];
   idlen := n + 1 + ln;
   if kind = sfunction then s := enter(cfunc) else s := enter(cproc);
   syms[s].adr := gnewlabel;
   syms[s].objt := t;
   if kind = sctor then syms[s].val := 1;
   if kind = sdtor then syms[s].val := 2;
   getsym;
   openscope;
   level := level + 1;
   selftyp := t;
   formals(s, kind = sfunction);
   closescope;
   level := level - 1;
   expect(ssemicolon, 12);
   v := isdirective('virtual  ');
   if v then begin
      if kind = sctor then error(130);
      getsym;
      expect(ssemicolon, 12)
   end;
   if ininterface then begin
      unitexport(s);
      if ownunit then syms[s].fwd := true else syms[s].ext := 1
   end else
      syms[s].fwd := true;
   { the method's name, to find and enter it; the token read after the
     heading (private, a field...) is put back after }
   svlen := idlen;
   for k := 1 to idlen do sv[k] := idbuf[k];
   idlen := ln;
   for k := 1 to ln do idbuf[k] := nm[k];
   f := findfield(t);
   if f <> 0 then begin
      { an inherited one: overridden }
      if flds[f].meth = 0 then error(69);
      if flds[f].virt > 0 then begin
         if not v then error(118);
         { a virtual method's heading is the inherited one's, but for
           Self and the parameters' names }
         k := flds[f].meth;
         if (syms[k].cls <> syms[s].cls) or
            (syms[k].val <> syms[s].val) or
            (syms[k].typ <> syms[s].typ) then error(127);
         if not congruent(syms[k].par + 1, syms[k].npar - 1,
                          syms[s].par + 1, syms[s].npar - 1) then
            error(127)
      end;
      flds[f].meth := s;
      flds[f].owner := t;
      flds[f].typ := syms[s].typ
   end else begin
      objentry(t, last);
      f := last;
      flds[f].meth := s;
      flds[f].typ := syms[s].typ
   end;
   if v and (flds[f].virt = 0) then begin
      typs[t].nvirt := typs[t].nvirt + 1;
      flds[f].virt := typs[t].nvirt;
      { the link to the table, after the fields of the first type with
        virtual methods, as TP 5.5 places it }
      if typs[t].vmtoff < 0 then begin
         typs[t].vmtoff := off;
         off := off + scalarsize
      end
   end
   else if (kind = sctor) and (typs[t].vmtoff < 0) then begin
      { a constructor's object has a table too, as in TP: TypeOf
        names it }
      typs[t].vmtoff := off;
      off := off + scalarsize
   end;
   idlen := svlen;
   for k := 1 to svlen do idbuf[k] := sv[k]
end;

{ object [(ancestor)] fields methods end: an object type, outermost }
function objecttype: integer;
var
   t, a, f, last, off, first, lastf, ty, k, s: integer;
   priv, more: boolean;
begin
   getsym;
   if (level <> 0) or (deftype = 0) then error(117);
   t := newtype(frecord, 0);
   typs[t].isobj := true;
   syms[deftype].typ := t;      { its methods may name it }
   off := 0;
   last := 0;
   if sy = slparen then begin
      getsym;
      a := declared;
      if syms[a].cls <> ctype then error(27);
      a := syms[a].typ;
      if not typs[a].isobj then error(117);
      getsym;
      expect(srparen, 17);
      typs[t].parent := a;
      typs[t].vmtoff := typs[a].vmtoff;
      typs[t].nvirt := typs[a].nvirt;
      off := typs[a].size;
      { the ancestor's fields and methods, its own now }
      f := typs[a].fld;
      while f <> 0 do begin
         if fldtop = fldmax then error(72);
         fldtop := fldtop + 1;
         flds[fldtop] := flds[f];
         flds[fldtop].next := 0;
         if last = 0 then typs[t].fld := fldtop
         else flds[last].next := fldtop;
         last := fldtop;
         f := flds[f].next
      end
   end;
   { fields, methods, and BP 7's private and public sections; a private
     entry of a used unit's type is hidden }
   priv := false;
   more := true;
   while more do
   { private and public are directives, names anywhere else (TP's
     TextRec has a field Private) }
   if isdirective('private  ') then begin
      priv := true;
      getsym
   end else if isdirective('public   ') then begin
      priv := false;
      getsym
   end else if sy = sident then begin
      first := fldtop + 1;
      repeat
         needident;
         if findfield(t) <> 0 then error(69);
         objentry(t, last);
         getsym;
         k := ord(sy = scomma);
         if k = 1 then getsym
      until k = 0;
      lastf := fldtop;
      expect(scolon, 14);
      ty := typeden;
      for f := first to lastf do begin
         flds[f].typ := ty;
         flds[f].off := off;
         flds[f].hidden := priv and ininterface and not ownunit;
         off := off + room(typs[ty].size)
      end;
      if sy <> send then expect(ssemicolon, 12)
   end else if sy in [sprocedure, sfunction, sctor, sdtor] then begin
      f := fldtop;
      methodhead(t, off, last);
      if fldtop > f then
         flds[fldtop].hidden := priv and ininterface and not ownunit
   end else
      more := false;
   expect(send, 23);
   typs[t].size := off;
   { the virtual-method table: a unit's interface exports it }
   if typs[t].vmtoff >= 0 then begin
      typs[t].vmtlab := gnewlabel;
      if ininterface then begin
         { named for its users: the type's name and a dot }
         idlen := syms[deftype].len + 1;
         for k := 1 to idlen - 1 do
            idbuf[k] := pool[syms[deftype].name + k - 1];
         idbuf[idlen] := '.';
         s := enter(cvar);
         unitexport(s);
         typs[t].vmtsym := s;
         if not ownunit then gquietdata(true)
      end;
      gvmtbegin(t);
      for k := 1 to typs[t].nvirt do begin
         f := typs[t].fld;
         while f <> 0 do begin
            if flds[f].virt = k then gvmtslot(flds[f].meth);
            f := flds[f].next
         end
      end;
      gvmtend;
      gquietdata(false)
   end;
   objecttype := t
end;

{ Turbo's untyped file: records of a size reset gives; one type, made
  once, as any two such files are the same type }
function untypedfile: integer;
begin
   if tufile = 0 then begin
      tufile := newtype(ffile, tprec + filehdr + room(1));
      typs[tufile].base := tbyte;
      typs[tufile].lo := 2
   end;
   untypedfile := tufile
end;

function typeden;
var
   t, s, n, off, last: integer;
   pk, known, ptr, strptr: boolean;
begin
   pk := sy = spacked;
   if pk then getsym;
   ptr := (sy = sarrow) or caretlone and (sy = sstring);
   strptr := false;
   if sy = sarrow then begin
      getsym;
      { Turbo's ^string: a pointer to string[255] }
      strptr := turbo and (sy = sstrkw);
      if not strptr then needident
   end else if ptr then begin
      { Turbo's ^T scanned as a control character: here a pointer to
        T }
      idlen := 1;
      idbuf[1] := caretch;
      sy := sident
   end;
   if strptr then begin
      t := newtype(fpointer, scalarsize);
      typs[t].base := tpstr(255);
      getsym
   end else if ptr then begin
      t := newtype(fpointer, scalarsize);
      s := lookup;
      known := false;
      if s >= scopesym[scopetop] then          { s = 0 is below it }
         if syms[s].cls = ctype then known := syms[s].typ <> 0;
      if known then
         typs[t].base := syms[s].typ
      else if intypepart then begin
         if fwdtop = fwdmax then error(73);
         fwdtop := fwdtop + 1;
         fwdptr[fwdtop] := t;
         fwdlen[fwdtop] := idlen;
         fwdname[fwdtop] := keepname
      end else begin
         if s = 0 then error(11);
         if syms[s].cls <> ctype then error(27);
         typs[t].base := syms[s].typ
      end;
      getsym
   end else if sy = slparen then begin
      t := newtype(fenum, scalarsize);
      n := 0;
      repeat
         getsym;
         needident;
         s := enter(cconst);
         syms[s].typ := t;
         syms[s].val := n;
         n := n + 1;
         getsym
      until sy <> scomma;
      expect(srparen, 17);
      typs[t].lo := 0;
      typs[t].hi := n - 1;
      if turbo then
         if n <= 256 then typs[t].size := 1 else typs[t].size := 2
   end else if turbo and ((sy = sprocedure) or (sy = sfunction))
   then begin
      { Turbo's procedural type: its signature a routine's symbol, of
        a name no identifier can be }
      n := ord(sy = sfunction);
      getsym;
      sigcount := sigcount + 1;
      off := sigcount;
      idlen := 1;
      idbuf[1] := '$';
      while off > 0 do begin
         idlen := idlen + 1;
         idbuf[idlen] := chr(ord('0') + off mod 10);
         off := off div 10
      end;
      if n = 1 then s := enter(cfunc) else s := enter(cproc);
      openscope;
      level := level + 1;
      formals(s, n = 1);
      closescope;
      level := level - 1;
      t := newtype(fproc, scalarsize);
      typs[t].base := s
   end else if turbo and (sy = sobject) then
      t := objecttype
   else if sy = sstrkw then begin
      { Turbo's string[n], string being string[255] }
      getsym;
      n := 255;
      if sy = slbrack then begin
         getsym;
         constant(s, n);
         if host(s) <> tint then error(30);
         if (n < 1) or (n > 255) then error(112);
         expect(srbrack, 16)
      end;
      t := tpstr(n)
   end else if sy = sarray then begin
      getsym;
      expect(slbrack, 16);
      t := arraytype(pk)
   end else if sy = srecord then begin
      getsym;
      t := newtype(frecord, 0);
      typs[t].packd := pk;
      off := 0;
      last := 0;
      fieldlist(t, off, last);
      typs[t].size := room(off);
      expect(send, 23)
   end else if sy = sset then begin
      getsym;
      expect(sof, 22);
      s := ordtype(off, last);
      if (off < 0) or (last > setmax) then error(63);
      t := newtype(fset, setsize);
      typs[t].base := s
   end else if sy = sfile then begin
      getsym;
      if turbo and (sy <> sof) then begin
         t := untypedfile
      end else begin
         expect(sof, 22);
         s := typeden;
         if hasfile(s) then error(98);
         if turbo then
            t := newtype(ffile, tprec + filehdr + room(typs[s].size))
         else
            t := newtype(ffile, filehdr + room(typs[s].size));
         typs[t].base := s
      end
   end
   else if sy = sident then begin
      s := declared;
      if syms[s].cls = ctype then begin
         if syms[s].typ = 0 then error(90);
         t := syms[s].typ;
         getsym
      end else
         t := subrange
   end else
      t := subrange;
   typeden := t
end;

{ the identifier just read, kept in parpool: where it starts }
function parname: integer;
var
   k: integer;
begin
   if parpooltop + idlen > poolmax then error(51);
   parname := parpooltop + 1;
   for k := 1 to idlen do parpool[parpooltop + k] := idbuf[k];
   parpooltop := parpooltop + idlen
end;

{ a type identifier, read: its type }
function typeident: integer;
var
   s: integer;
begin
   needident;
   s := declared;
   if syms[s].cls <> ctype then error(27);
   if syms[s].typ = 0 then error(90);
   typeident := syms[s].typ;
   getsym
end;

{ a conformant array schema (ISO 6.6.3.7), after "array" ("packed array"
  if pk) and its "[" too unless bracket: a farray type marked cf, which
  is distinct from every other type.  The bound identifiers are entered
  when the list is done, and the words that will hold them are set then
  too }
{ BP 7's open array, array of T: a conformant schema of one dimension,
  its index integer from 0, its bounds' identifiers names no one can
  write }
function openarray: integer;
var
   t, el, nm, k: integer;
begin
   expect(sof, 22);
   el := typeident;
   sigcount := sigcount + 1;
   idlen := 1;
   idbuf[1] := '$';
   k := sigcount;
   while k > 0 do begin
      idlen := idlen + 1;
      idbuf[idlen] := chr(ord('0') + k mod 10);
      k := k div 10
   end;
   idlen := idlen + 1;
   idbuf[idlen] := 'l';
   nm := parname;
   idbuf[idlen] := 'h';
   k := parname;
   t := newtype(farray, 0);
   typs[t].idx := tint;
   typs[t].base := el;
   typs[t].lo := -maxint;
   typs[t].hi := maxint;
   typs[t].cf := true;
   typs[t].openarr := true;
   typs[t].blev := level;
   typs[t].bnm := nm;
   typs[t].bl1 := idlen;
   typs[t].bl2 := idlen;
   openarray := t
end;

function schema(pk, bracket: boolean): integer;
var
   t, it, el, nm, hn, l1, l2: integer;
   ipk: boolean;
begin
   if bracket then expect(slbrack, 16);
   needident;
   nm := parname;
   l1 := idlen;
   getsym;
   expect(sdotdot, 78);
   needident;
   hn := parname;
   l2 := idlen;
   getsym;
   expect(scolon, 14);
   it := typeident;
   if not isordinal(it) then error(61);
   if sy = ssemicolon then begin
      { the abbreviated form: "; spec" for "] of array [spec" }
      if pk then error(77);
      getsym;
      el := schema(false, false)
   end else begin
      expect(srbrack, 77);
      expect(sof, 22);
      if (sy = spacked) or (sy = sarray) then begin
         if pk then error(27);     { a packed schema's is a type
                                     identifier }
         ipk := sy = spacked;
         if ipk then getsym;
         expect(sarray, 67);
         el := schema(ipk, true)
      end else
         el := typeident
   end;
   t := newtype(farray, 0);
   typs[t].idx := it;
   typs[t].base := el;
   if typs[it].form = fint then begin
      typs[t].lo := -maxint;
      typs[t].hi := maxint
   end else
      bounds(it, typs[t].lo, typs[t].hi);
   typs[t].pk := pk and bytesized(el);
   typs[t].packd := pk;
   typs[t].cf := true;
   typs[t].blev := level;
   typs[t].bnm := nm;
   typs[t].bl1 := l1;
   typs[t].bl2 := l2;
   schema := t
end;

{ the bound identifiers of the conformant array schema t, entered }
procedure enterbounds(t: integer);
var
   k, b: integer;
begin
   while typs[t].cf do begin
      idlen := typs[t].bl1;
      for k := 1 to idlen do idbuf[k] := parpool[typs[t].bnm + k - 1];
      b := enter(cbound);
      syms[b].typ := typs[t].idx;
      syms[b].adr := typs[t].bnd;
      idlen := typs[t].bl2;
      for k := 1 to idlen do
         idbuf[k] := parpool[typs[t].bnm + typs[t].bl1 + k - 1];
      b := enter(cbound);
      syms[b].typ := typs[t].idx;
      syms[b].adr := typs[t].bnd + scalarsize;
      t := typs[t].base
   end
end;

{ the low (or high) bound of array type t: a constant, or the frame word
  of a conformant array's }
procedure bound(t: integer; high: boolean; var b: item);
begin
   b.typ := tint;
   b.r := 0;
   b.val := 0;
   b.pk := false;
   b.novar := true;
   if typs[t].cf then begin
      b.mode := mlocal;
      b.lev := typs[t].blev;
      b.adr := typs[t].bnd;
      if high then b.adr := b.adr + scalarsize
   end else begin
      b.mode := mconst;
      b.lev := 0;
      b.adr := 0;
      if high then b.val := typs[t].hi else b.val := typs[t].lo
   end
end;

{ the bytes an element of array t takes: a constant, unless the element
  is a conformant array, when it is computed into a register }
procedure stride(t: integer; var st: item);
var
   el: integer;
   s, lo, hi: item;
begin
   el := typs[t].base;
   if typs[t].pk then mkconst(st, tint, 1)
   else if typs[el].cf then begin
      stride(el, s);
      bound(el, false, lo);
      bound(el, true, hi);
      gcsize(st, lo, hi, s, true)
   end else
      mkconst(st, tint, room(typs[el].size))
end;

{ the bytes array t takes, likewise }
procedure csize(t: integer; var s: item);
var
   st, lo, hi: item;
begin
   if typs[t].cf then begin
      stride(t, st);
      bound(t, false, lo);
      bound(t, true, hi);
      gcsize(s, lo, hi, st, false)
   end else
      mkconst(s, tint, typs[t].size)
end;

{ -------------------------------------------------------- expressions }


{ the identifier in idbuf as a field of an open with statement: x is
  that field, and the identifier has been read }
procedure designator(s: integer; var x: item); forward;

{ s is a function whose body is being compiled, here or outside }
function funcactive(s: integer): boolean;
var
   l: integer;
   a: boolean;
begin
   a := false;
   if syms[s].cls = cfunc then
      for l := 1 to level do
         if active[l] = s then a := true;
   funcactive := a
end;

{ x := function s's result, being assigned in its body }
procedure resultof(s: integer; var x: item);
begin
   syms[s].resset := true;
   x.mode := mlocal;
   x.lev := syms[s].lev + 1;
   x.adr := gresultslot;
   x.typ := syms[s].typ;
   x.r := 0;
   x.val := 0;
   x.pk := false;
   x.novar := false;
   if istp(x.typ) then begin
      { a Turbo string result: through the hidden word }
      x.adr := gparadr(syms[s].nw - 1, syms[s].nw);
      gderef(x)
   end
end;

procedure withmethod(k, f: integer; var x: item); forward;

procedure objmethod(f: integer; var x: item); forward;

function withfield(var x: item): boolean;
var
   k, f, s: integer;
begin
   f := 0;
   k := withtop;
   s := lookup;
   while (k > 0) and (f = 0) do begin
      { a method's own parameters and locals are inner to its object's
        fields (its implicit with): they hide them }
      if withself[k] <> 0 then
         if s > 0 then
            if syms[s].lev >= syms[withself[k]].lev then k := 0;
      if k > 0 then begin
         f := findfield(withtyp[k]);
         if f = 0 then k := k - 1
      end
   end;
   if f <> 0 then begin
      if (flds[f].meth <> 0) and astarget and
         funcactive(flds[f].meth) then begin
         { the function method whose body this is: its result }
         getsym;
         resultof(flds[f].meth, x)
      end else if flds[f].meth <> 0 then begin
         { Turbo: a method of the with's object, called }
         getsym;
         withmethod(k, f, x)
      end else begin
         if withself[k] <> 0 then begin
            { a method's Self: its parameter read again }
            designator(withself[k], x);
            x.adr := x.adr + flds[f].off
         end else
            gwithfield(withs[k], x, flds[f].off);
         x.novar := (typs[withtyp[k]].packd or flds[f].istag) and
                    not turbo;
         x.typ := flds[f].typ;
         x.pk := false;
         getsym
      end
   end;
   lastvar := 0;
   withfield := f <> 0
end;

{ [ ] . ^ after a variable }
procedure selectors(var x: item);
var
   t, f, m: integer;
   i, lo, hi, span, st: item;
   done: boolean;
begin
   while sy in [slbrack, speriod, sarrow] do begin
      { a method's result selected from is not the statement }
      if methcalled and methfunc then methcalled := false;
      if sy = slbrack then begin
         getsym;
         repeat
            t := x.typ;
            if ischarptr(t) then begin
               { BP 7's p[i]: the character i past where p points }
               gload(x);
               m := gtempmark;
               expression(i);
               if host(i.typ) <> tint then error(29);
               gload(i);
               grelease(m);
               gop(splus, x, i);
               x.mode := mind;
               x.adr := 0;
               x.typ := tchar;
               x.pk := false;
               x.novar := false
            end else if istp(t) then begin
               { Turbo: s[i], s[0] its length byte }
               m := gtempmark;
               expression(i);
               if host(i.typ) <> tint then error(29);
               if i.mode <> mconst then gload(i);
               grelease(m);
               gindex(x, i, 0, typs[t].hi, 1, true);
               x.typ := tchar
            end else begin
            if typs[t].form <> farray then error(67);
            m := gtempmark;
            expression(i);
            if not compatible(i.typ, typs[t].idx) then error(29);
            if i.mode <> mconst then gload(i);
            grelease(m);
            if typs[t].cf then begin
               gload(i);
               bound(t, false, lo);
               bound(t, true, hi);
               mkconst(span, tint, 0);
               stride(t, st);
               gcindex(x, i, lo, hi, span, st, typs[t].pk)
            end else if typs[t].pk then
               gindex(x, i, typs[t].lo, typs[t].hi, 1, true)
            else
               gindex(x, i, typs[t].lo, typs[t].hi,
                      room(typs[typs[t].base].size), false);
            x.novar := typs[t].packd and not turbo;
            x.typ := typs[t].base
            end;
            done := sy <> scomma;
            if not done then getsym
         until done;
         expect(srbrack, 77)
      end else if sy = speriod then begin
         getsym;
         if typs[x.typ].form <> frecord then error(66);
         needident;
         f := findfield(x.typ);
         if f = 0 then error(65);
         if flds[f].meth <> 0 then begin
            { Turbo: obj.method, called; Self the object }
            getsym;
            objmethod(f, x)
         end else begin
            gselectable(x);
            x.adr := x.adr + flds[f].off;
            { of the structure it is a part of, not of those around
              that (ISO 6.6.3.3) }
            x.novar := (typs[x.typ].packd or flds[f].istag) and
                       not turbo;
            x.typ := flds[f].typ;
            x.pk := false;
            getsym
         end
      end else begin
         getsym;
         t := typs[x.typ].base;
         if isfile(x.typ) then begin
            if turbo then error(132);
            gfilebuf(x)
         end else begin
            if typs[x.typ].form <> fpointer then error(68);
            gderefptr(x)
         end;
         x.novar := false;
         { Turbo's untyped pointer: what it points at is untyped }
         if t = 0 then t := tvoid;
         x.typ := t
      end
   end
end;

{ the variable symbol s names (its identifier already read), selectors
  too }
procedure designator;
begin
   x.typ := syms[s].typ;
   x.r := 0;
   x.val := 0;
   x.pk := false;
   if syms[s].lev = 0 then begin
      x.mode := mglob;
      x.lev := 0;
      x.adr := syms[s].adr
   end else begin
      x.mode := mlocal;
      x.lev := syms[s].lev;
      x.adr := syms[s].adr
   end;
   x.novar := false;
   if syms[s].isvarpar then gderef(x);
   if sy in [slbrack, speriod, sarrow] then begin
      selectors(x);
      lastvar := 0
   end else
      lastvar := s
end;

{ the variable the last designator named whole is assigned to: from a
  routine nested in its block that is a threat to it as a for
  statement's control, and inside such a for statement an error }
procedure threaten;
var
   k: integer;
begin
   if lastvar <> 0 then begin
      if syms[lastvar].lev < level then syms[lastvar].threat := true;
      { Turbo's control variable may be assigned in its loop }
      if not turbo then
         for k := 1 to fortop do
            if forvars[k] = lastvar then error(91)
   end
end;

{ a variable access, from its identifier }
procedure variable(var x: item); forward;

procedure call(s: integer; var x: item); forward;

{ whether a variable of type v may be seen as a t, as TP has it: of the
  same size, or (an ordinal v) of no greater }
function castfits(t, v: integer): boolean;
begin
   if v = tvoid then castfits := true
   else if isordinal(v) then castfits := typs[t].size <= typs[v].size
   else if isfile(v) then
      { a file variable is TP's record with p7's state after it: seen
        as a TextRec or a FileRec, the record }
      castfits := typs[t].size <= typs[v].size
   else castfits := typs[t].size = typs[v].size
end;

{ Turbo's variable cast, T(v), after T: v's storage seen as a T.  A
  pointer type's cast may be of any value, its target then the variable
  (Pointer(@x)^) }
procedure varcast(t: integer; var x: item);
var
   isval: boolean;
begin
   expect(slparen, 16);
   isval := false;
   if typs[t].form = fpointer then begin
      expression(x);
      isval := not (x.mode in [mglob, mlocal, mind])
   end else
      variable(x);
   expect(srparen, 17);
   if isval then begin
      if not isordinal(x.typ) and
         not (typs[x.typ].form in [fpointer, fproc]) then error(116);
      gload(x);
      x.typ := t;
      x.pk := false;
      if sy <> sarrow then error(68);
      selectors(x)
   end else begin
      if not castfits(t, x.typ) then error(116);
      gvarcast(x, t);                { a big-endian machine's low end }
      x.typ := t;
      x.pk := false;
      if sy in [speriod, slbrack, sarrow] then selectors(x)
   end
end;

procedure variable;
var
   s: integer;
begin
   if turbo and (sy = slparen) then begin
      { Turbo's (p)^: a pointer's target, its type forgotten when p is
        untyped (FileRec((@F)^)) }
      getsym;
      expression(x);
      expect(srparen, 17);
      if typs[x.typ].form <> fpointer then error(68);
      if not (sy in [speriod, slbrack, sarrow]) then error(68);
      selectors(x)
   end else if turbo and (sy = sfile) then begin
      { Turbo's File(v): v seen as an untyped file }
      getsym;
      varcast(untypedfile, x)
   end else begin
      needident;
      if withfield(x) then
         selectors(x)
      else begin
         s := declared;
         if turbo and (syms[s].cls = ctype) then begin
            getsym;
            varcast(syms[s].typ, x)
         end else if turbo and (syms[s].cls = cfunc) then begin
            { Turbo: f(...)^, a pointer function's target }
            getsym;
            call(s, x);
            if typs[x.typ].form <> fpointer then error(34);
            if sy <> sarrow then error(34);
            selectors(x)
         end else begin
            if syms[s].cls <> cvar then error(34);
            getsym;
            designator(s, x)
         end
      end
   end
end;

{ and, or or xor of two 16-bit halves (0..65535) }
function bits16(op: symbol; a, b: integer): integer;
var
   i, p, r, ba, bb, bit: integer;
begin
   r := 0;
   p := 1;
   for i := 1 to 16 do begin
      ba := a mod 2;
      bb := b mod 2;
      if op = sand then bit := ba * bb
      else if op = sor then bit := ord(ba + bb > 0)
      else bit := (ba + bb) mod 2;
      r := r + bit * p;
      if i < 16 then p := p * 2;
      a := a div 2;
      b := b div 2
   end;
   bits16 := r
end;

{ Turbo's constant a op b for and, or, xor, shl and shr: 32 bits, two's
  complement, done in halves so that nothing overflows }
function bitfold(op: symbol; a, b: integer): integer;
var
   ah, al, bh, bl, i: integer;
begin
   split16(a, ah, al);
   if op in [sand, sor, sxor] then begin
      split16(b, bh, bl);
      ah := bits16(op, ah, bh);
      al := bits16(op, al, bl)
   end else if (b < 0) or (b > 31) then begin
      ah := 0;
      al := 0
   end else
      for i := 1 to b do
         if op = sshl then begin
            al := al * 2;
            ah := (ah * 2 + al div 65536) mod 65536;
            al := al mod 65536
         end else begin
            al := al div 2 + ah mod 2 * 32768;
            ah := ah div 2
         end;
   bitfold := join16(ah, al)
end;

{ the one integer below -maxint }
function leastint(v: integer): boolean;
begin
   if v < 0 then leastint := v + maxint < 0 else leastint := false
end;

{ the product of two halves (0..65535) as two halves }
procedure mul16(a, b: integer; var h, l: integer);
var
   t0, t1: integer;
begin
   t0 := a mod 256 * b;
   t1 := a div 256 * b;
   l := t0 mod 65536 + t1 mod 256 * 256;
   h := t0 div 65536 + t1 div 256 + l div 65536;
   l := l mod 65536
end;

{ Turbo's constant a + b, a - b and a * b: 32 bits, wrapping, done in
  halves so that nothing overflows here }
function wrapfold(op: symbol; a, b: integer): integer;
var
   ah, al, bh, bl, h, l, h2, l2: integer;
begin
   split16(a, ah, al);
   split16(b, bh, bl);
   if op = sstar then begin
      mul16(al, bl, h, l);
      mul16(ah, bl, h2, l2);
      h := h + l2;
      mul16(al, bh, h2, l2);
      h := h + l2
   end else if op = splus then begin
      l := al + bl;
      h := ah + bh + l div 65536
   end else begin
      l := al + 65536 - bl;
      h := ah + 65535 - bh + l div 65536
   end;
   wrapfold := join16(h mod 65536, l mod 65536)
end;

{ the constant -v }
function negconst(v: integer): integer;
begin
   if not leastint(v) then negconst := -v
   else begin
      if not turbo then overflow;
      negconst := v
   end
end;

{ x := x op y, folded when both are constants }
procedure fold(op: symbol; var x: item; var y: item);
var
   a, b, r: integer;
begin
   a := x.val;
   b := y.val;
   r := 0;
   if turbo and (op in [splus, sminus, sstar]) then
      r := wrapfold(op, a, b)
   else if op = splus then begin
      if b > 0 then begin
         if a > maxint - b then overflow
      end else if b < 0 then
         if a < -maxint - b - 1 then overflow;
      r := a + b
   end else if op = sminus then begin
      if b < 0 then begin
         if a > maxint + b then overflow
      end else if b > 0 then
         if a < -maxint + b - 1 then overflow;
      r := a - b
   end else if op = sstar then begin
      if leastint(a) and (b <> 0) and (b <> 1) or
         leastint(b) and (a <> 0) and (a <> 1) then overflow;
      if (a <> 0) and (b <> 0) and not leastint(a) and
         not leastint(b) then
         if abs(b) > maxint div abs(a) then overflow;
      r := a * b
   end else if op = sdiv then begin
      if b = 0 then error(44);
      if b = -1 then r := negconst(a) else r := a div b
   end else if op = smod then begin
      { ISO: the divisor positive, the result not negative; Turbo:
        the remainder, the dividend's sign }
      if (b <= 0) and not turbo or (b = 0) then error(44);
      if b <> -1 then r := a - (a div b) * b;
      if (r < 0) and not turbo then r := r + b
   end else if (op in [sand, sor, sxor, sshl, sshr]) and
               (host(x.typ) = tint) then
      r := bitfold(op, a, b)
   else if op = sand then r := ord((a = 1) and (b = 1))
   else if op = sor then r := ord((a = 1) or (b = 1))
   else if op = sxor then r := ord(a <> b)
   else if op = seql then r := ord(a = b)
   else if op = sneq then r := ord(a <> b)
   else if op = slss then r := ord(a < b)
   else if op = sleq then r := ord(a <= b)
   else if op = sgtr then r := ord(a > b)
   else if op = sgeq then r := ord(a >= b);
   x.val := r
end;

procedure binary(op: symbol; var x, y: item);
var
   rel, bits: boolean;
   f: typform;
   w: integer;
begin
   rel := op in [seql, sneq, slss, sleq, sgtr, sgeq];
   f := typs[x.typ].form;
   if turbo and ((op = splus) or rel) and strish(x) and strish(y) and
      (istp(x.typ) or istp(y.typ) or isstring(y.typ) or
       (op = splus)) then begin
      { Turbo strings: + joins, the relations compare; a char on the
        left of a relation is compared as it is }
      tostr(y);
      if op = splus then begin
         tostr(x);
         gstrcat(x, y);
         x.typ := tpstr(255)
      end else begin
         gstrcmp(op, x, y, not istp(x.typ));
         x.typ := tbool
      end
   end else if op = sin then begin
      if typs[y.typ].form <> fset then error(75);
      if not isordinal(x.typ) then error(43);
      if y.typ <> tempty then
         if host(typs[y.typ].base) <> host(x.typ) then error(29);
      gin(x, y);
      x.typ := tbool
   end else if f = fset then begin
      if not compatible(x.typ, y.typ) then error(29);
      if op in [splus, sminus, sstar] then begin
         gsetop(op, x, y);
         if x.typ = tempty then x.typ := y.typ
      end else if op in [seql, sneq, sleq, sgeq] then begin
         gsetrel(op, x, y);
         x.typ := tbool
      end else
         error(76)
   end else if (op in [splus, sminus]) and (ischarptr(x.typ) or
               turbo and isstring(x.typ) and (typs[x.typ].lo = 0) and
               (host(y.typ) = tint)) then begin
      { a zero-based char array here is a PChar }
      if not ischarptr(x.typ) then topchar(x);
      { BP 7's PChar arithmetic: p + n, p - n a PChar, p - q their
        distance }
      if host(y.typ) <> tint then topchar(y);    { p - buf }
      gload(x);
      gload(y);
      if host(y.typ) = tint then
         gop(op, x, y)
      else if (op = sminus) and ischarptr(y.typ) then begin
         gop(op, x, y);
         x.typ := tint
      end else
         error(76)
   end else if isstring(x.typ) then begin
      if not rel then error(76);
      if not compatible(x.typ, y.typ) then error(29);
      gstrrel(op, x, y, strcount(x.typ));
      x.typ := tbool
   end else if f = fpointer then begin
      if (op <> seql) and (op <> sneq) then error(76);
      if not compatible(x.typ, y.typ) then error(29);
      gop(op, x, y);
      x.typ := tbool
   end else if (x.typ = treal) or (y.typ = treal) or
               (op = sslash) then begin
      if (x.typ <> treal) and (host(x.typ) <> tint) then error(29);
      if (y.typ <> treal) and (host(y.typ) <> tint) then error(29);
      if turbo and (x.mode = mconst) and (y.mode = mconst) and
         (op in [splus, sminus, sstar, sslash]) then begin
         { Turbo's constant expressions: a real one worked now }
         if x.typ <> treal then x.val := gcrealint(x.val);
         if y.typ <> treal then y.val := gcrealint(y.val);
         x.val := gcrealop(op, x.val, y.val);
         x.typ := treal
      end else if op in [splus, sminus, sstar, sslash] then begin
         grealop(op, x, y);
         x.typ := treal
      end else if rel then begin
         grealop(op, x, y);
         x.typ := tbool
      end else
         error(76)
   end else begin
      if not isscalar(x.typ) or not isscalar(y.typ) then error(76);
      { Turbo: and, or, xor of integers are bitwise }
      bits := turbo and (op in [sand, sor, sxor]) and
              (host(x.typ) = tint);
      if (op in [splus, sminus, sstar, sdiv, smod, sshl, sshr]) or bits
      then begin
         if (host(x.typ) <> tint) or (host(y.typ) <> tint) then
            error(30)
      end else if op = sslash then
         error(32)
      else if op in [sand, sor, sxor] then begin
         if (host(x.typ) <> tbool) or (host(y.typ) <> tbool) then
            error(31)
      end else if not compatible(x.typ, y.typ) then
         error(29);
      { Turbo works integers in the type that holds both operands
        (a shift, the left one's), wrapping }
      w := tint;
      if turbo and not rel and (host(x.typ) = tint) then
         if op in [sshl, sshr] then w := unitype(x)
         else w := arithtype(x, y);
      if (x.mode = mconst) and (y.mode = mconst) then fold(op, x, y)
      else begin
         { a 16-bit value shifts right as its 16 bits }
         if (op = sshr) and (w <> tint) then gnorm(x, tword);
         gop(op, x, y);
         { BP 7's $Q+: + - * must fit their work type }
         if qcheck and (w <> tint) and
            (op in [splus, sminus, sstar]) then
            gnormq(x, w);
         if w <> tint then gnorm(x, w)
      end;
      if rel then x.typ := tbool
      else if turbo and (host(x.typ) = tint) then
         if x.mode = mconst then x.typ := tint else x.typ := w
      else x.typ := host(x.typ)
   end
end;

{ Turbo: an integer x, not a constant, as a set's element: its low byte,
  with $R+ an error if there is more }
procedure setelem(var x: item);
begin
   if turbo then
      if (host(x.typ) = tint) and (x.mode <> mconst) then begin
         gload(x);
         gcheck(x, 0, 255);
         gnorm(x, tbyte)
      end
end;

{ ready x to be an operator's left operand }
procedure leftop(op: symbol; var x: item);
begin
   if turbo and (op = splus) and isstring(x.typ) and
      (typs[x.typ].lo = 0) then
      { a zero-based char array: a string or a PChar, as the right
        operand says (binary) }
   else if turbo and
      (op in [splus, seql, sneq, slss, sleq, sgtr, sgeq]) and
      (isstring(x.typ) or (op = splus) and (host(x.typ) = tchar))
   then
      { a Turbo string operand made one now, while it is on top }
      tostr(x)
   else if op = sin then begin
      gload(x);
      setelem(x)
   end
   else if isscalar(x.typ) and (x.mode <> mconst) then gload(x)
end;

{ a value parameter or assignment's source y, checked against type t and
  loaded; a subrange is checked against its bounds }
procedure loadas(t: integer; var y: item);
var
   lo, hi: integer;
begin
   if (t <> treal) and (y.typ = treal) then error(29);
   if (t = treal) and (y.typ <> treal) then begin
      if y.mode = mconst then y.val := gcrealint(y.val) else gtoreal(y);
      y.typ := treal
   end;
   if typs[t].form = fsubr then begin
      if y.mode = mconst then begin
         if (y.val < typs[t].lo) or (y.val > typs[t].hi) then error(53)
      end else begin
         gload(y);
         if (typs[y.typ].form <> fsubr) or
            (typs[y.typ].lo < typs[t].lo) or
            (typs[y.typ].hi > typs[t].hi) then
            gcheck(y, typs[t].lo, typs[t].hi)
      end
   end else if turbo and (y.mode = mreg) and
               (typs[t].form in [fbool, fenum]) then begin
      { Turbo: succ and the casts leave it to the assignment }
      bounds(t, lo, hi);
      gcheck(y, lo, hi)
   end
end;

{ a set value y going into a variable of set type t: no element may lie
  outside t's base type.  Turbo's variable has the bytes its base type
  needs, and what is in the others is dropped }
procedure setcheck(t: integer; var y: item);
var
   lo, hi: integer;
begin
   bounds(typs[t].base, lo, hi);
   if (lo > 0) or (hi < setmax) then
      if turbo then begin
         lo := lo div 8 * 8;
         hi := hi div 8 * 8 + 7;
         if (lo > 0) or (hi < setmax) then
            if (y.typ <> tempty) and
               ((y.typ <> t) or (y.mode = mtemp)) then
               gsetmask(y, lo, hi)
      end else if y.typ <> tempty then gsetcheck(y, lo, hi)
end;

{ types a and b are the same, or are equivalent conformant array
  schemas }
function equivalent(a, b: integer): boolean;
var
   e: boolean;
begin
   e := a = b;
   if not e then
      if typs[a].cf then
         if typs[b].cf then
            if (typs[a].idx = typs[b].idx) and
               (typs[a].packd = typs[b].packd) then
               e := equivalent(typs[a].base, typs[b].base);
   equivalent := e
end;

{ parameter lists a (na of them) and b (nb) are congruent (ISO
  6.6.3.6) }
function congruent;
var
   i: integer;
   c: boolean;
begin
   c := na = nb;
   i := 0;
   while c and (i < na) do begin
      c := (pars[a + i].kind = pars[b + i].kind) and
           (pars[a + i].cfirst = pars[b + i].cfirst) and
           equivalent(pars[a + i].typ, pars[b + i].typ);
      if c and (pars[a + i].kind >= 2) then
         c := congruent(pars[a + i].sub, pars[a + i].nsub,
                        pars[b + i].sub, pars[b + i].nsub);
      i := i + 1
   end;
   congruent := c
end;

{ array type at is conformable with the conformant array schema t (ISO
  6.6.3.8); if at is itself a conformant array's, its bounds are checked
  when they are passed }
procedure conformable(at, t: integer);
var
   done: boolean;
begin
   done := false;
   if typs[t].openarr then begin
      { BP 7's open array: any array of its element type }
      if typs[at].form <> farray then error(100);
      if typs[at].base <> typs[t].base then error(100);
      done := true
   end;
   while not done do begin
      if typs[at].form <> farray then error(100);
      if typs[at].packd <> typs[t].packd then error(100);
      if not compatible(typs[at].idx, typs[t].idx) then error(100);
      if not typs[at].cf then
         if (typs[at].lo < typs[t].lo) or
            (typs[at].hi > typs[t].hi) then
            error(100);
      if typs[typs[t].base].cf then begin
         at := typs[at].base;
         t := typs[t].base
      end else begin
         if typs[at].base <> typs[t].base then error(100);
         done := true
      end
   end
end;

{ the bounds of array type at, as argument words for the conformant
  array schema t: each dimension's low and high }
procedure cfbounds(at, t: integer);
var
   b, c: item;
   k: integer;
   done: boolean;
begin
   done := false;
   if typs[t].openarr then begin
      { BP 7's open array: 0, and the actual's count less one }
      mkconst(b, tint, 0);
      gload(b);
      if typs[at].cf then begin
         bound(at, true, c);
         gload(c);
         bound(at, false, b);
         gload(b);
         gop(sminus, c, b)
      end else begin
         mkconst(c, tint, typs[at].hi - typs[at].lo);
         gload(c)
      end;
      done := true
   end;
   if not done then
   repeat
      for k := 0 to 1 do begin
         bound(at, k = 1, b);
         gload(b);
         if typs[at].cf then
            if (typs[at].lo < typs[t].lo) or
               (typs[at].hi > typs[t].hi) then
               gcheck(b, typs[t].lo, typs[t].hi)
      end;
      if typs[typs[t].base].cf then begin
         at := typs[at].base;
         t := typs[t].base
      end else
         done := true
   until done
end;

{ a call of the procedure or function s, its identifier already read }
{ ---------------------------- Turbo's pointers and procedural values }

{ a routine s that a procedural type t's value may be: outermost, and
  its parameters and result as t's signature has them }
function fitsproc(s, t: integer): boolean;
var
   g: integer;
begin
   g := typs[t].base;
   fitsproc := (syms[s].cls = syms[g].cls) and
               (syms[s].typ = syms[g].typ) and (syms[s].lev = 0) and
               not syms[s].isformal and
               congruent(syms[s].par, syms[s].npar, syms[g].par,
                         syms[g].npar)
end;

{ the value for a procedural type t: a routine (its address), or
  another procedural variable (not called); TP 5.5 has no nil here,
  only @f := nil }
procedure procvalue(var x: item; t: integer);
var
   s: integer;
begin
   begin
      needident;
      s := lookup;
      if s = 0 then error(11);
      if (syms[s].cls = cproc) or (syms[s].cls = cfunc) then begin
         if not fitsproc(s, t) then error(85);
         getsym;
         gprocaddr(s, x);
         x.typ := t
      end else begin
         variable(x);
         if typs[x.typ].form <> fproc then error(29)
      end
   end
end;

{ @x, or Addr(x): a variable's address; a routine's; a procedural
  variable's value (TP's @f) }
procedure atop(var x: item);
var
   s: integer;
begin
   needident;
   s := lookup;
   if withfield(x) then begin
      { a field of an open with (a method's Self's among them) }
      selectors(x);
      if typs[x.typ].form = fproc then gload(x) else gaddr(x)
   end else if s = 0 then
      error(11)
   else if ((syms[s].cls = cproc) or (syms[s].cls = cfunc)) and
      not syms[s].isformal then begin
      getsym;
      gprocaddr(s, x)
   end else begin
      variable(x);
      if typs[x.typ].form = fproc then gload(x) else gaddr(x)
   end;
   x.mode := mreg;
   x.typ := tptr
end;

procedure call;
var
   save, mark, n, p, t, v, at, inmem: integer;
   a, rt, vt, st, mem: item;
   done, str, via, isself: boolean;
begin
   { a call through a procedural variable: its code address is in a
     temporary already (callvar) }
   via := callvia;
   vt := viatemp;
   callvia := false;
   { a method: its Self (the instance's address) is in a temporary }
   isself := selfvia;
   st := selftemp;
   selfvia := false;
   { Turbo: a string function's result goes to a temporary made before
     the registers are kept }
   str := false;
   if syms[s].cls = cfunc then str := istp(syms[s].typ);
   if str then gstrresult(rt);
   gspill(save, mark);
   n := 0;
   inmem := 0;
   if isself then begin
      gselfarg(st);
      n := 1
   end;
   if sy = slparen then begin
      getsym;
      repeat
         if n >= syms[s].npar then error(35);
         p := syms[s].par + n;
         t := pars[p].typ;
         if pars[p].kind >= 2 then begin
            { a procedure or function, passed with its static link }
            v := declared;
            if pars[p].kind = 2 then begin
               if syms[v].cls <> cproc then error(85)
            end else if syms[v].cls <> cfunc then error(85);
            if syms[v].typ <> t then error(85);
            if syms[v].ext = 2 then error(105);
            if not congruent(syms[v].par, syms[v].npar,
                             pars[p].sub, pars[p].nsub) then
               error(85);
            getsym;
            gprocarg(v)
         end else if typs[t].cf then begin
            if pars[p].isvar then begin
               variable(a);
               { Turbo packs to the byte: a packed element (a
                 string's character) is a variable like any }
               if a.pk and not turbo or a.novar then error(74);
               threaten
            end else begin
               expression(a);
               if typs[a.typ].cf then error(102)
            end;
            if pars[p].cfirst then begin
               conformable(a.typ, t);
               at := a.typ;
               gaddr(a);
               cfbounds(at, t)
            end else begin
               { the same type as the first of its specification's }
               if a.typ <> at then error(101);
               gaddr(a)
            end
         end else if pars[p].isvar and pars[p].isconst then begin
            { BP 7's const: a value of the type, by its address; an
              untyped one, any variable }
            expression(a);
            if t = tvoid then begin
               if not (a.mode in [mglob, mlocal, mind]) then error(34)
            end else if istp(t) then begin
               if not strish(a) then error(29);
               tostr(a)
            end else if (a.typ <> t) and not compatible(t, a.typ) then
               error(29);
            gaddr(a)
         end else if pars[p].isvar then begin
            variable(a);
            { Turbo's $V-: any string for a var string parameter; any
              variable for an untyped one }
            if (a.typ <> t) and (t <> tvoid) then
               if not (istp(a.typ) and istp(t) and
                       (not vstrict or (t = topenstr))) and
                  not (typs[t].isobj and isancestor(t, a.typ)) then
                  error(29);
            { Turbo packs to the byte: a packed element (a string's
              character) is a variable like any }
            if a.pk and not turbo or a.novar then error(74);
            threaten;
            gaddr(a)
         end else if typs[t].form = fproc then begin
            { Turbo: a procedural value parameter }
            procvalue(a, t);
            gload(a)
         end else if istp(t) then begin
            { Turbo: a string value parameter, passed by its address
              and copied by the callee }
            expression(a);
            if not strish(a) then error(29);
            tostr(a);
            gaddr(a)
         end else begin
            expression(a);
            if hasfile(t) then error(84);
            { the formal's type first: a descendant (or a pointer to
              one) goes where its ancestor is wanted, not the reverse }
            if ischarptr(t) then topchar(a);
            if not compatible(t, a.typ) then error(29);
            if isscalar(t) then begin
               loadas(t, a);
               gload(a)
            end else begin
               if typs[t].form = fset then setcheck(t, a);
               gaddr(a)
            end
         end;
         n := n + 1;
         done := sy <> scomma;
         if not done then begin
            getsym;
            { many arguments: the first of them wait in storage }
            if gtight then gargstore(mem, inmem, syms[s].nw)
         end
      until done;
      if sy <> srparen then error(56);
      getsym
   end;
   if n <> syms[s].npar then error(35);
   { a string function's result: the temporary's address, last }
   if str then gstrarg(rt);
   if inmem > 0 then gargstored(mem, inmem);
   if via then
      gcallind(vt, save, mark)
   else if syms[s].isformal then
      gcallformal(syms[s].lev, syms[s].adr, save, mark)
   else gcall(s, syms[s].lev + 1, save, mark);
   if str then begin
      x := rt;
      x.typ := syms[s].typ
   end else if syms[s].cls = cfunc then begin
      x.typ := syms[s].typ;
      gresult(x)
   end else if turbo and (syms[s].val = 1) and (syms[s].objt <> 0) then
   begin
      { a Turbo constructor: whether it built the object }
      x.typ := tbool;
      gresult(x)
   end
end;

{ a file variable, the argument of a file procedure or function }
procedure filearg(var f: item);
begin
   variable(f);
   if not isfile(f.typ) then error(82)
end;

{ Turbo's $I+: after an I/O operation, its error ends the program }
procedure iocheck;
begin
   if turbo and iochk then giochk
end;

{ ---------------------------------------------- Turbo's method calls }

{ method f of object type t called, the instance's address in temporary
  ts: through the virtual-method table unless static (a type.method
  call), the instance's link set first for a constructor when setvmt }
procedure methodcall(var ts: item; t, f: integer;
                     static, setvmt: boolean; var x: item);
var
   s: integer;
   vt: item;
begin
   s := flds[f].meth;
   if setvmt and (syms[s].val = 1) and (typs[t].vmtoff >= 0) then
      gsetvmt(ts, typs[t].vmtoff, t);
   if (flds[f].virt > 0) and not static then begin
      gvirtcheck(ts, typs[t].vmtoff);
      gvirt(ts, vt, typs[t].vmtoff, flds[f].virt);
      viatemp := vt;
      callvia := true
   end;
   selfvia := true;
   selftemp := ts;
   call(s, x);
   methcalled := true;
   { a constructor gives a boolean too }
   methfunc := (syms[s].cls = cfunc) or (syms[s].val = 1)
end;

{ ts := the address of instance x, kept in a temporary }
procedure selfaddr(var x, ts: item);
begin
   gaddr(x);
   gprocsave(x, ts)
end;

{ ts := the address the innermost method's Self holds }
procedure curself(var ts: item);
var
   k: integer;
   x: item;
begin
   k := withtop;
   while (k > 0) and (withself[k] = 0) do k := k - 1;
   if k = 0 then error(117);
   x.mode := mlocal;
   x.lev := syms[withself[k]].lev;
   x.adr := syms[withself[k]].adr;
   x.typ := tptr;
   x.r := 0;
   x.val := 0;
   x.pk := false;
   x.novar := false;
   gprocsave(x, ts)
end;

{ obj.method: method f of the object x, called; a constructor sets
  the object's link to its type's table first }
procedure objmethod;
var
   ts: item;
   m: integer;
begin
   m := x.typ;
   selfaddr(x, ts);
   methodcall(ts, m, f, false, true, x)
end;

{ Turbo's type.method: an ancestor's method, called on the current
  Self, statically (and a constructor sets no link) }
procedure typemethod(t: integer; var x: item);
var
   f: integer;
   ts: item;
begin
   if not typs[t].isobj then error(66);
   getsym;
   needident;
   f := findfield(t);
   if f = 0 then error(65);
   if flds[f].meth = 0 then error(65);
   getsym;
   curself(ts);
   methodcall(ts, t, f, true, false, x)
end;

{ BP 7's inherited m: the method m of the ancestor of the object whose
  method this is, called statically on Self }
procedure inherited(var x: item);
var
   k, t, f: integer;
   ts: item;
begin
   getsym;
   t := 0;
   for k := 1 to level do
      if active[k] <> 0 then
         if syms[active[k]].objt <> 0 then t := syms[active[k]].objt;
   if t = 0 then error(117);
   t := typs[t].parent;
   if t = 0 then error(65);
   needident;
   f := findfield(t);
   if f = 0 then error(65);
   if flds[f].meth = 0 then error(65);
   getsym;
   curself(ts);
   methodcall(ts, t, f, true, false, x)
end;

{ Turbo's new(p, Init(...)) as a function: x := the new object's
  address, its constructor called }
procedure newfunc(var x: item);
var
   s, pt, t, f, lab: integer;
   ts, y, z: item;
begin
   expect(slparen, 16);
   s := declared;
   if syms[s].cls <> ctype then error(27);
   pt := syms[s].typ;
   if typs[pt].form <> fpointer then error(68);
   t := typs[pt].base;
   getsym;
   gnewptr(y, typs[t].size, hasfile(t));
   y.typ := pt;
   gprocsave(y, ts);
   if sy = scomma then begin
      getsym;
      needident;
      f := findfield(t);
      if f = 0 then error(65);
      if syms[flds[f].meth].val <> 1 then error(65);
      getsym;
      methodcall(ts, t, f, false, true, z);
      methcalled := false;
      gnewfail(z, ts, lab);       { Fail: disposed of, nil }
      glabel(lab)
   end;
   expect(srparen, 17);
   gtempload(ts, x);
   x.typ := pt
end;

{ method f of the object of open with k, called }
procedure withmethod;
var
   ts: item;
begin
   if withself[k] <> 0 then curself(ts)
   else begin
      gwithfield(withs[k], x, 0);
      x.typ := withtyp[k];
      selfaddr(x, ts)
   end;
   { a constructor sets the link, but not on a method's own Self }
   methodcall(ts, withtyp[k], f, false, withself[k] = 0, x)
end;

procedure stdfunc(code: integer; var x: item);
var
   f, n, e: item;
   lo, hi, s, w: integer;
   nm: packed array [1..21] of char;
begin
   if (code = 26) or (code = 23) and (sy <> slparen) then begin
      { pi; random without a range: a real }
      if code = 26 then begin
         realnd := 21;
         nm := '314159265358979323846';
         for s := 1 to 21 do realdig[s] := ord(nm[s]) - ord('0');
         mkconst(x, treal, gcreal(false, -20))
      end else begin
         designator(randsym, f);
         grandom(f, x, true);
         x.typ := treal
      end
   end else if (code = 40) or (code = 41) then begin
      { BP 7's High, Low: of an ordinal type, an array's index, a
        string's length (Low 0), an open array's (Low 0) }
      expect(slparen, 16);
      needident;
      s := lookup;
      if s = 0 then error(11);
      if syms[s].cls = ctype then begin
         w := syms[s].typ;
         getsym;
         f.mode := mconst
      end else begin
         variable(f);
         w := f.typ
      end;
      if typs[w].cf then begin
         { an open array: 0 to the high bound it was passed }
         if code = 41 then begin
            gfree(f);
            mkconst(x, tint, 0)
         end else begin
            gfree(f);
            bound(w, true, x);
            gload(x)
         end
      end else begin
         if f.mode <> mconst then gfree(f);
         if typs[w].form = farray then begin
            lo := typs[w].lo;
            hi := typs[w].hi;
            w := typs[w].idx
         end else if istp(w) then begin
            lo := 0;
            hi := typs[w].hi;
            w := tint
         end else begin
            if not isordinal(w) then error(43);
            if typs[w].form = fint then begin
               lo := typs[w].lo;
               hi := typs[w].hi
            end else
               bounds(w, lo, hi)
         end;
         if code = 40 then mkconst(x, w, hi) else mkconst(x, w, lo)
      end;
      expect(srparen, 17)
   end else if code = 39 then begin   { TypeOf: its table's address }
      expect(slparen, 16);
      needident;
      { a type, or a variable (a method's own field among them) }
      s := lookup;
      if s > 0 then
         if syms[s].cls <> ctype then s := 0;
      if s > 0 then begin
         w := syms[s].typ;
         if not typs[w].isobj or (typs[w].vmtoff < 0) then error(117);
         getsym;
         gtypeof(x, w, 0, false)
      end else begin
         variable(x);
         w := x.typ;
         if not typs[w].isobj or (typs[w].vmtoff < 0) then error(117);
         gtypeof(x, w, typs[w].vmtoff, true)
      end;
      x.typ := tptr;
      expect(srparen, 17)
   end else if code = 36 then begin   { Addr(x) }
      expect(slparen, 16);
      atop(x);
      expect(srparen, 17)
   end else if (code = 37) or (code = 38) then begin
      { MemAvail, MaxAvail }
      gmemavail(x);
      x.typ := tint
   end else if code = 34 then begin   { ParamCount }
      gparamcount(x);
      x.typ := tint16
   end else if code = 35 then begin   { ParamStr(n) }
      expect(slparen, 16);
      expression(x);
      if host(x.typ) <> tint then error(30);
      gload(x);
      expect(srparen, 17);
      gparamstr(x);
      x.typ := tpstr(255)
   end else if code = 31 then begin   { IOResult }
      gioresult(x);
      x.typ := tint16
   end else if (code = 32) or (code = 33) then begin
      { filepos, filesize }
      expect(slparen, 16);
      filearg(f);
      if istext(f.typ) then error(131);
      expect(srparen, 17);
      if code = 32 then gfilefn('p7_fpos ', f, x, false)
      else gfilefn('p7_fsize', f, x, false);
      gfree(f);
      x.typ := tint;
      iocheck
   end else if (code >= 27) and (code <= 30) then begin
      { Turbo's string functions }
      expect(slparen, 16);
      expression(x);
      if not strish(x) then error(29);
      if code = 27 then begin         { length }
         if isstring(x.typ) then begin
            gfree(x);
            mkconst(x, tint, strcount(x.typ))
         end else if not istp(x.typ) then begin
            gfree(x);
            mkconst(x, tint, 1)
         end else begin
            if x.mode = mtemp then begin
               gaddr(x);
               x.mode := mind;
               x.adr := 0
            end;
            x.typ := tbyte;
            x.pk := false;
            gload(x)
         end;
         x.typ := tint16
      end else begin
         tostr(x);
         if code = 28 then begin      { copy(s, i, n) }
            expect(scomma, 56);
            expression(f);
            if host(f.typ) <> tint then error(30);
            gload(f);
            expect(scomma, 56);
            expression(n);
            if host(n.typ) <> tint then error(30);
            gload(n);
            gstrcopy(x, f, n);
            x.typ := tpstr(255)
         end else if code = 29 then begin   { pos(sub, s) }
            expect(scomma, 56);
            expression(f);
            if not strish(f) then error(29);
            tostr(f);
            gstrpos(x, f);
            x.typ := tint16
         end else                     { concat(s, ...) }
            while sy = scomma do begin
               getsym;
               expression(f);
               if not strish(f) then error(29);
               tostr(f);
               gstrcat(x, f);
               x.typ := tpstr(255)
            end
      end;
      expect(srparen, 17)
   end else if code = 21 then begin   { sizeof: a type or a variable }
      expect(slparen, 16);
      s := 0;
      if sy = sident then begin
         { a type; anything else (a with's field among them) is a
           variable }
         s := lookup;
         if s > 0 then
            if syms[s].cls = ctype then begin
               s := declared;
               w := syms[s].typ;
               getsym
            end else
               s := 0
      end;
      if s = 0 then begin
         variable(f);
         w := f.typ;
         gfree(f)
      end;
      mkconst(x, tint, typs[w].size);
      expect(srparen, 17)
   end else if code in [16, 17, 50, 51] then begin
      { eof, eoln; Turbo's SeekEof, SeekEoln }
      if sy = slparen then begin
         getsym;
         variable(f);
         if not isfile(f.typ) then error(82);
         expect(srparen, 17)
      end else
         designator(inputsym, f);
      if code <> 16 then
         if not istext(f.typ) then error(83);
      if code = 17 then gfilepred('p7_eoln ', f, x)
      else if code = 50 then gfilepred('p7_seof ', f, x)
      else if code = 51 then gfilepred('p7_seln ', f, x)
      else if turbo and istext(f.typ) then
         gfilepred('p7_teof ', f, x)
      else gfilepred('p7_eof  ', f, x);
      x.typ := tbool;
      iocheck
   end else begin
   expect(slparen, 16);
   expression(x);
   if code = 23 then begin            { random(n): 0 .. n - 1 }
      if host(x.typ) <> tint then error(30);
      gload(x);
      n := x;
      designator(randsym, f);
      grandom(f, n, false);
      x := n;
      x.typ := tword
   end else if code = 22 then begin   { upcase }
      if host(x.typ) <> tchar then error(29);
      if x.mode = mconst then begin
         if (x.val >= gchar('a')) and (x.val <= gchar('z')) then
            x.val := x.val - gchar('a') + gchar('A')
      end else
         gupcase(x);
      x.typ := tchar
   end else if (code = 24) or (code = 25) then begin   { frac, int }
      if (x.typ <> treal) and (host(x.typ) <> tint) then error(29);
      if x.typ <> treal then begin
         if x.mode = mconst then x.val := gcrealint(x.val)
         else gtoreal(x);
         x.typ := treal
      end;
      if code = 24 then grealcall('p7_frac ', x, true)
      else grealcall('p7_int  ', x, true)
   end else if code >= 18 then begin  { hi, lo, swap: Turbo's }
      if host(x.typ) <> tint then error(30);
      if x.mode = mconst then begin
         split16(x.val, lo, hi);       { hi: the low half }
         if code = 18 then x.val := hi div 256
         else if code = 19 then x.val := hi mod 256
         else x.val := hi mod 256 * 256 + hi div 256
      end else
         gbyteop(code, x);
      if code = 20 then x.typ := tword else x.typ := tbyte
   end else if turbo and (code = 1) and (x.typ = treal) and
               (x.mode = mconst) then
      x.val := gcrealabs(x.val)
   else if (code <= 2) and (x.typ = treal) then
      grealfn(code, x)
   else if code >= 8 then begin    { trunc .. arctan: of a real }
      if (x.typ <> treal) and (host(x.typ) <> tint) then error(29);
      if x.typ <> treal then begin
         if x.mode = mconst then x.val := gcrealint(x.val)
         else gtoreal(x);
         x.typ := treal
      end;
      if turbo and (code <= 9) and (x.mode = mconst) then
         mkconst(x, tint, gcrealtoint(x.val, code = 9))
      else if code = 8 then gtrunc(x)
      else if code = 9 then grealcall('p7_round', x, false)
      else if code = 10 then grealcall('sin     ', x, true)
      else if code = 11 then grealcall('cos     ', x, true)
      else if code = 12 then grealcall('exp     ', x, true)
      else if code = 13 then grealcall('p7_ln   ', x, true)
      else if code = 14 then grealcall('p7_sqrt ', x, true)
      else grealcall('atan    ', x, true);
      if code <= 9 then x.typ := tint
   end else if code = 1 then begin { abs }
      if host(x.typ) <> tint then error(30);
      w := tint;
      if turbo then w := unitype(x);
      if x.mode = mconst then begin
         if x.val < 0 then x.val := negconst(x.val)
      end
      else begin
         gabs(x);
         gnorm(x, w)
      end;
      x.typ := w
   end else if code = 2 then begin { sqr }
      if host(x.typ) <> tint then error(30);
      w := tint;
      if turbo then w := unitype(x);
      if x.mode = mconst then begin
         if turbo then x.val := wrapfold(sstar, x.val, x.val)
         else begin
            if leastint(x.val) then overflow;
            if x.val <> 0 then
               if abs(x.val) > maxint div abs(x.val) then overflow;
            x.val := x.val * x.val
         end;
         { TP 5.5 squares even a constant in its work type }
         if w <> tint then begin
            split16(x.val, hi, lo);
            if (w = tint16) and (lo >= 32768) then x.val := lo - 65536
            else x.val := lo
         end
      end else begin
         gsqr(x);
         gnorm(x, w)
      end;
      x.typ := w
   end else if code = 3 then begin { odd }
      if host(x.typ) <> tint then error(30);
      if x.mode = mconst then x.val := ord(odd(x.val)) else godd(x);
      x.typ := tbool
   end else if code = 4 then begin { ord }
      if not isordinal(x.typ) then error(43);
      if x.mode <> mconst then gload(x);
      x.typ := tint
   end else if code = 5 then begin { chr }
      if host(x.typ) <> tint then error(30);
      if x.mode = mconst then begin
         if turbo then begin
            split16(x.val, hi, lo);
            x.val := lo mod 256           { Turbo: the low byte }
         end else if (x.val < 0) or (x.val > 255) then error(53)
      end else begin
         gload(x);
         if turbo then gnorm(x, tbyte) else gcheck(x, 0, 255)
      end;
      x.typ := tchar
   end else if (code = 6) or (code = 7) then begin  { succ, pred }
      if not isordinal(x.typ) then error(43);
      w := 0;
      if turbo and (host(x.typ) = tint) and (x.mode <> mconst) then
         w := owntype(x);
      { loaded at its own width before it is widened: a byte read as an
        integer reads its neighbour too (on S/370 the wrong end) }
      if x.mode <> mconst then gload(x);
      x.typ := host(x.typ);
      if x.mode = mconst then begin
         if code = 6 then begin
            if x.val = maxint then overflow;
            x.val := x.val + 1
         end else begin
            if leastint(x.val) then overflow;
            x.val := x.val - 1
         end;
         if (x.typ <> tint) and not turbo then begin
            bounds(x.typ, lo, hi);
            if (x.val < lo) or (x.val > hi) then error(53)
         end
      end else begin
         if x.typ = tint then begin
            lo := 0;
            hi := 0
         end else
            bounds(x.typ, lo, hi);
         if turbo and (x.typ <> tint) then begin
            { no check: an assignment makes it.  A character is a byte }
            mkconst(e, tint, 13 - 2 * code);
            gop(splus, x, e);
            if x.typ = tchar then gnorm(x, tbyte)
         end else if code = 6 then
            gaddconst(x, 1, x.typ = tint, lo, hi)
         else gaddconst(x, -1, x.typ = tint, lo, hi);
         if w <> 0 then begin
            gnorm(x, w);
            x.typ := w
         end
      end
   end;
   expect(srparen, 17)
   end
end;

{ [ ... ], the bracket already read }
procedure setconstructor(var x: item);
var
   bits: setbits;
   anybits, made, done: boolean;
   e, e2, t: item;
   eltyp, v: integer;
begin
   for v := 0 to setmax do bits[v] := false;
   anybits := false;
   made := false;
   eltyp := 0;
   if sy <> srbrack then
      repeat
         expression(e);
         if not isordinal(e.typ) then error(43);
         if eltyp = 0 then eltyp := host(e.typ)
         else if host(e.typ) <> eltyp then error(29);
         if e.mode <> mconst then gload(e);
         setelem(e);
         if sy = sdotdot then begin
            getsym;
            expression(e2);
            if host(e2.typ) <> eltyp then error(29);
            if (e.mode = mconst) and (e2.mode = mconst) and
               not made then begin
               if e.val <= e2.val then begin
                  if (e.val < 0) or (e2.val > setmax) then error(63);
                  for v := e.val to e2.val do bits[v] := true;
                  anybits := true
               end
            end else begin
               gload(e2);
               setelem(e2);
               gload(e);
               if not made then begin
                  gsettemp(bits, anybits, t);
                  made := true
               end;
               gsetrange(t, e, e2)
            end
         end else if (e.mode = mconst) and not made then begin
            if (e.val < 0) or (e.val > setmax) then error(63);
            bits[e.val] := true;
            anybits := true
         end else begin
            gload(e);
            if not made then begin
               gsettemp(bits, anybits, t);
               made := true
            end;
            gsetadd(t, e)
         end;
         done := sy <> scomma;
         if not done then getsym
      until done;
   expect(srbrack, 77);
   if made then x := t else gconstset(bits, x);
   if eltyp = 0 then x.typ := tempty else x.typ := setof(eltyp)
end;

{ x := the routine whose code address procedural variable x holds,
  called (a function, its result) }
procedure callvar(var x: item);
var
   g: integer;
begin
   g := typs[x.typ].base;
   gprocsave(x, viatemp);
   callvia := true;
   call(g, x)
end;

{ Turbo's cast t(y): an ordinal or a pointer made another, cut or
  extended to t's width; else a variable of t's size seen as a t }
procedure typecast(t: integer; var x: item);
var
   y: item;
   h, l: integer;
   val: boolean;
begin
   expect(slparen, 16);
   expression(y);
   expect(srparen, 17);
   val := (isordinal(t) or (typs[t].form in [fpointer, fproc])) and
          (y.typ <> tvoid);
   if val then
      val := isordinal(y.typ) or
             (typs[y.typ].form in [fpointer, fproc]);
   if val then begin
      if y.mode = mconst then begin
         if typs[t].size < 4 then begin
            split16(y.val, h, l);
            if typs[t].size = 1 then begin
               l := l mod 256;
               if (typs[t].lo < 0) and (l >= 128) then l := l - 256
            end else if (typs[t].lo < 0) and (l >= 32768) then
               l := l - 65536;
            y.val := l
         end
      end else begin
         gload(y);
         gnorm(y, t)
      end;
      x := y
   end else begin
      if not (y.mode in [mglob, mlocal, mind]) then error(116);
      if not castfits(t, y.typ) then error(116);
      gvarcast(y, t);
      x := y;
      x.pk := false
   end;
   x.typ := t;
   if sy in [speriod, slbrack, sarrow] then selectors(x)
end;

{ a sign before x: - negates it; either needs a number }
procedure applysign(neg: boolean; var x: item);
var
   w: integer;
begin
   if x.typ = treal then begin
      if neg then
         if x.mode = mconst then x.val := gcrealneg(x.val)
         else grealneg(x)
   end else begin
      if host(x.typ) <> tint then error(30);
      if neg then
         if x.mode = mconst then x.val := negconst(x.val)
         else if turbo then begin
            { Turbo: a word negated is a longint; the rest, an
              integer at least }
            w := unitype(x);
            if w = tword then w := tint;
            gneg(x);
            gnorm(x, w);
            x.typ := w
         end else
            gneg(x)
   end
end;

procedure factor(var x: item);
var
   s, i, w, b, k: integer;
   neg: boolean;
   bits: setbits;
begin
   if turbo and ((sy = splus) or (sy = sminus)) then begin
      { Turbo: a sign may begin a factor, as in a * -b }
      neg := sy = sminus;
      getsym;
      factor(x);
      applysign(neg, x)
   end else if sy = snumber then begin
      mkconst(x, tint, ival);
      getsym
   end else if sy = srealnum then begin
      mkconst(x, treal, gcreal(false, realexp));
      getsym
   end else if (sy = sstring) and (strlen = 0) then begin
      gstrempty(x);
      x.typ := tpstr(0);
      getsym
   end else if sy = sstring then begin
      if strlen = 1 then
         mkconst(x, tchar, gchar(strbuf[1]))
      else begin
         gstrlit(x);
         x.typ := strtype(strlen);
         x.novar := true            { a literal: BP 7's PChar takes it }
      end;
      getsym
   end else if sy = snil then begin
      mkconst(x, tnil, 0);
      getsym
   end else if sy = slbrack then begin
      getsym;
      setconstructor(x)
   end else if sy = slparen then begin
      getsym;
      expression(x);
      expect(srparen, 17)
   end else if sy = snot then begin
      getsym;
      factor(x);
      if turbo and (host(x.typ) = tint) then begin
         { Turbo: not of an integer is bitwise, in its own type }
         if x.mode = mconst then x.val := -x.val - 1
         else begin
            w := owntype(x);
            gbitnot(x);
            gnorm(x, w);
            x.typ := w
         end
      end else begin
         if host(x.typ) <> tbool then error(31);
         if x.mode = mconst then x.val := 1 - x.val else gnot(x);
         x.typ := tbool
      end
   end else if sy = sat then begin
      getsym;
      atop(x)
   end else if turbo and (sy = sinherited) then
      inherited(x)
   else if sy = sident then begin
      if withfield(x) then
         selectors(x)
      else begin
         s := declared;
         getsym;
         if turbo and (syms[s].cls = ctype) and (sy = slparen) then
            typecast(syms[s].typ, x)
         else if turbo and (syms[s].cls = ctype) and (sy = speriod) then
            typemethod(syms[s].typ, x)
         else if turbo and (syms[s].cls = cstdproc) and
                 (syms[s].val = 3) then
            newfunc(x)
         else if syms[s].cls = cconst then begin
            if syms[s].typ = tpstrs[0] then begin
               gstrempty(x);
               x.typ := syms[s].typ
            end else if isstring(syms[s].typ) then begin
               strlen := typs[syms[s].typ].hi;
               for i := 1 to strlen do
                  strbuf[i] := parpool[syms[s].val + i - 1];
               gstrlit(x);
               x.typ := syms[s].typ
            end else if (typs[syms[s].typ].form = fset) or
                        (syms[s].typ = tempty) then begin
               { Turbo's set constant: its bits from the pool }
               for i := 0 to 31 do begin
                  b := ord(parpool[syms[s].val + i]);
                  for k := 0 to 7 do begin
                     bits[i * 8 + k] := odd(b);
                     b := b div 2
                  end
               end;
               gconstset(bits, x);
               x.typ := syms[s].typ
            end else
               mkconst(x, syms[s].typ, syms[s].val)
         end else if syms[s].cls = cvar then designator(s, x)
         else if syms[s].cls = cfunc then begin
            call(s, x);
            { Turbo: f(...)^, a pointer result dereferenced }
            if turbo and (sy = sarrow) and
               (typs[x.typ].form = fpointer) then begin
               w := typs[x.typ].base;
               gderefptr(x);
               x.novar := false;
               x.typ := w;
               getsym;
               if sy in [speriod, slbrack, sarrow] then selectors(x)
            end
         end
         else if syms[s].cls = cstdfunc then stdfunc(syms[s].val, x)
         else if syms[s].cls = cbound then begin
            { neither a constant nor a variable: a frame word, read }
            x.mode := mlocal;
            x.typ := syms[s].typ;
            x.lev := syms[s].lev;
            x.adr := syms[s].adr;
            x.val := 0;
            x.r := 0;
            x.pk := false;
            x.novar := true;
            gload(x)
         end else error(33)
      end;
      { Turbo: a procedural variable of a function type is called (a
        variable being declared has no type yet) }
      if turbo and (x.mode <> mconst) and (x.typ > 0) then
         if typs[x.typ].form = fproc then
            if syms[typs[x.typ].base].cls = cfunc then callvar(x)
   end else
      error(33)
end;

procedure term(var x: item); forward;

{ x and y, x or y: y is evaluated only when x does not decide (ISO 7185
  leaves this to the implementation; Turbo Pascal and FPC do the same) }
procedure shortcircuit(op: symbol; var x: item; isterm: boolean);
var
   y: item;
   lab, m: integer;
begin
   if host(x.typ) <> tbool then error(31);
   gload(x);
   m := gtempmark;
   lab := gshortbegin(op, x);
   if isterm then factor(y) else term(y);
   if host(y.typ) <> tbool then error(31);
   gload(y);
   grelease(m);
   gshortend(x, y, lab);
   x.typ := tbool
end;

procedure term;
var
   op: symbol;
   y: item;
begin
   factor(x);
   while sy in [sstar, sslash, sdiv, smod, sand, sshl, sshr] do begin
      op := sy;
      getsym;
      if (op = sand) and (x.mode <> mconst) and
         (host(x.typ) = tbool) and not fullbool then
         shortcircuit(op, x, true)
      else begin
         leftop(op, x);
         factor(y);
         binary(op, x, y)
      end
   end
end;

procedure simpleexpr;
var
   op: symbol;
   y: item;
   signed, neg: boolean;
begin
   { Turbo's sign belongs to the factor (factor): -16 shr 2 is (-16)
     shr 2 }
   signed := not turbo and ((sy = splus) or (sy = sminus));
   neg := sy = sminus;
   if signed then getsym;
   term(x);
   if signed then applysign(neg, x);
   while sy in [splus, sminus, sor, sxor] do begin
      op := sy;
      getsym;
      if (op = sor) and (x.mode <> mconst) and
         (host(x.typ) = tbool) and not fullbool then
         shortcircuit(op, x, false)
      else begin
         leftop(op, x);
         term(y);
         binary(op, x, y)
      end
   end
end;

procedure expression;
var
   op: symbol;
   y: item;
   save, at: integer;
   tight: boolean;
begin
   { few registers left: those in use wait on the stack meanwhile }
   tight := gtight;
   if tight then gspill(save, at);
   simpleexpr(x);
   if sy in [seql, sneq, slss, sleq, sgtr, sgeq, sin] then begin
      op := sy;
      getsym;
      leftop(op, x);
      simpleexpr(y);
      binary(op, x, y)
   end;
   if tight then gunspill(x, save, at)
end;

{ a boolean expression, loaded, with its set temporaries released }
procedure condition(var x: item);
var
   m: integer;
begin
   m := gtempmark;
   expression(x);
   if host(x.typ) <> tbool then error(31);
   if x.mode <> mconst then gload(x);
   grelease(m)
end;

{ an ordinal expression, loaded, with its set temporaries released }
procedure ordinal(var x: item);
var
   m: integer;
begin
   m := gtempmark;
   expression(x);
   if not isordinal(x.typ) then error(43);
   gload(x);
   grelease(m)
end;

{ a bound of a for statement whose variable has type t: Turbo's is
  assigned to it, so range-checked or cut to its width; ISO checks it
  only if the loop runs (gforbegin) }
procedure forbound(t: integer; var x: item);
var
   m: integer;
begin
   if turbo then begin
      m := gtempmark;
      expression(x);
      if not isordinal(x.typ) then error(43);
      if not compatible(x.typ, t) then error(29);
      loadas(t, x);
      if (typs[t].form = fsubr) and (x.mode <> mconst) then
         if (typs[x.typ].form <> fsubr) or
            (typs[x.typ].lo < typs[t].lo) or
            (typs[x.typ].hi > typs[t].hi) then gnorm(x, t);
      gload(x);
      grelease(m)
   end else begin
      ordinal(x);
      if not compatible(x.typ, t) then error(29)
   end
end;

{ --------------------------------------------------------- statements }

{ x := y }
procedure assign(var x, y: item);
var
   n: item;
begin
   if isfile(x.typ) then error(54);
   if ischarptr(x.typ) then topchar(y);
   if istp(x.typ) then begin
      { Turbo: a string, a char or a char array, cut to x's length }
      if not strish(y) then error(29);
      tostr(y);
      gstrasg(x, y, typs[x.typ].hi)
   end else if not compatible(x.typ, y.typ) and
               { Turbo: char arrays of one length, whatever their
                 bounds }
               not (turbo and isstring(x.typ) and isstring(y.typ) and
                    (strcount(x.typ) = strcount(y.typ))) then
      error(29)
   else if isscalar(x.typ) then begin
      loadas(x.typ, y);
      gstore(x, y)
   end else begin
      if typs[x.typ].form = fset then setcheck(x.typ, y);
      if typs[x.typ].cf then begin
         csize(x.typ, n);
         gcopyv(x, y, n)
      end else if typs[x.typ].isobj and (typs[x.typ].vmtoff >= 0) then
         gobjcopy(x, y, typs[x.typ].size, typs[x.typ].vmtoff)
      else
         gcopy(x, y, typs[x.typ].size)
   end
end;

{ one element of write or writeln to the text file f }
procedure writeone(var x, f: item);
var
   w, d: item;
   t: integer;
begin
   if istp(x.typ) then begin          { Turbo's string }
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else
         mkconst(w, tint, 0);
      gload(w);
      gwrtstr(x, w, f)
   end else if turbo and isstring(x.typ) and (typs[x.typ].lo = 0) then
   begin
      { BP 7: a zero-based char array written up to its #0 (all of it
        when it has none, as TP 5.5 writes it) }
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else
         mkconst(w, tint, 0);
      gload(w);
      gwrstr('p7_wrz  ', x, w, strcount(x.typ), f)
   end else if isstring(x.typ) then begin
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else
         mkconst(w, tint, strcount(x.typ));
      gload(w);
      gwrstr('p7_wrs  ', x, w, strcount(x.typ), f)
   end else if ischarptr(x.typ) then begin
      { BP 7: a PChar written, its characters up to the #0 }
      gload(x);
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else
         mkconst(w, tint, 0);
      gload(w);
      gwrite('p7_wrpc ', 2, f)
   end else if x.typ = treal then begin
      gload(x);
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else if turbo and n87 then
         mkconst(w, tint, 23)        { $N+: the 8087's field }
      else if turbo then
         mkconst(w, tint, 17)
      else
         mkconst(w, tint, 22);
      gload(w);
      if sy = scolon then begin
         getsym;
         expression(d);
         if host(d.typ) <> tint then error(30)
      end else
         mkconst(d, tint, -maxint);   { no fraction digits }
      gload(d);
      gwrreal(x, w, d, f)
   end else begin
      t := host(x.typ);
      if (t <> tint) and (t <> tbool) and (t <> tchar) then error(29);
      gload(x);
      if sy = scolon then begin
         getsym;
         expression(w);
         if host(w.typ) <> tint then error(30)
      end else if turbo and (t <> tchar) then
         mkconst(w, tint, 0)      { Turbo: as wide as it needs }
      else if t = tint then
         mkconst(w, tint, 11)
      else if t = tbool then
         mkconst(w, tint, 5)
      else
         mkconst(w, tint, 1);
      gload(w);
      if t = tint then gwrite('p7_wri  ', 2, f)
      else if t = tbool then gwrite('p7_wrb  ', 2, f)
      else gwrite('p7_wrc  ', 2, f)
   end
end;

{ the bytes of an element of array type t }
function elsize(t: integer): integer;
begin
   if typs[t].pk then elsize := 1
   else elsize := room(typs[typs[t].base].size)
end;

{ the arrays of pack or unpack agree: x unpacked, y packed; returns the
  number of elements y has }
function packcheck(var x, y: item): integer;
var
   n: integer;
begin
   if typs[x.typ].form <> farray then error(88);
   if typs[x.typ].pk then error(88);
   if not compatible(typs[x.typ].base, typs[y.typ].base) then error(29);
   n := typs[y.typ].hi - typs[y.typ].lo + 1;
   if n > typs[x.typ].hi - typs[x.typ].lo + 1 then error(53);
   packcheck := n
end;

{ pack or unpack's index into the unpacked array x: read and loaded }
procedure packindex(var x, i: item);
var
   m: integer;
begin
   if typs[x.typ].form <> farray then error(88);
   expect(scomma, 56);
   m := gtempmark;
   expression(i);
   if not compatible(i.typ, typs[x.typ].idx) then error(29);
   if i.mode <> mconst then gload(i);
   grelease(m)
end;

{ x := x[i], the first of n elements pack or unpack takes, all within
  x }
procedure packelem(var x, i: item; n: integer);
var
   t: integer;
begin
   t := x.typ;
   gindex(x, i, typs[t].lo, typs[t].hi - n + 1,
          room(typs[typs[t].base].size), false);
   x.typ := t
end;

{ pack(x, i, y) or unpack(y, x, i) where an array is a conformant one's:
  the number of elements y has, and so whether they all lie in x from i
  on, are known at run time }
procedure packconf(var x, y, i: item; ispack: boolean);
var
   t: integer;
   lo, hi, span, st: item;
begin
   if typs[x.typ].form <> farray then error(88);
   if typs[x.typ].pk then error(88);
   if not compatible(typs[x.typ].base, typs[y.typ].base) then error(29);
   gload(i);
   bound(y.typ, false, lo);
   bound(y.typ, true, hi);
   gspan(span, lo, hi);
   t := x.typ;
   bound(t, false, lo);
   bound(t, true, hi);
   mkconst(st, tint, elsize(t));
   gcindex(x, i, lo, hi, span, st, false);
   x.typ := t;
   if ispack then gpackv(x, y, span, elsize(t), elsize(y.typ))
   else gpackv(y, x, span, elsize(y.typ), elsize(t))
end;

{ write writeln new dispose read readln reset rewrite get put page pack
  unpack: codes 1 to 13 }
{ halt's argument, the exit status, if it has one (0 if not), and the
  call: Turbo's halt, and under E+ in ISO mode the era's (Pascal/VS,
  Stanford Pascal: the step's return code) }
procedure haltargs;
var
   x: item;
begin
   if sy = slparen then begin
      getsym;
      expression(x);
      if host(x.typ) <> tint then error(30);
      expect(srparen, 17)
   end else
      mkconst(x, tint, 0);
   ghalt(x)
end;

procedure stdproc(code: integer);
var
   x, y, f, b, s, ts, ps: item;
   t, v, l, vt: integer;
   paren, more, text, objnew, far: boolean;
begin
   if (code = 1) or (code = 2) or (code = 5) or (code = 6) then begin
      if code <= 2 then designator(outputsym, f)
      else designator(inputsym, f);
      paren := sy = slparen;
      more := false;
      if paren then begin
         getsym;
         if code <= 2 then expression(x) else begin
            variable(x);
            threaten
         end;
         more := true;
         if isfile(x.typ) then begin
            f := x;
            more := sy = scomma;
            if more then begin
               getsym;
               if code <= 2 then expression(x) else begin
                  variable(x);
                  threaten
               end
            end
         end
      end;
      text := istext(f.typ);
      if ((code = 2) or (code = 6)) and not text then error(83);
      while more do begin
         if text and (code <= 2) then
            writeone(x, f)
         else if text and istp(x.typ) then
            gfilestr(f, x, typs[x.typ].hi)
         else if text and ischarptr(x.typ) then begin
            { BP 7: the line's characters into where the PChar points,
              a #0 after }
            gload(x);
            mkconst(y, tint, maxint);
            gload(y);
            gwrite('p7_rdpc ', 2, f)
         end else if text and turbo and isstring(x.typ) and
                 (typs[x.typ].lo = 0) then begin
            { and into a zero-based char array, as many as leave room
              for the #0 }
            gaddr(x);
            mkconst(y, tint, strcount(x.typ) - 1);
            gload(y);
            gwrite('p7_rdpc ', 2, f)
         end else if text then begin
            t := host(x.typ);
            if t = tint then begin
               gfilefn('p7_rdi  ', f, y, false);
               y.typ := tint
            end else if t = tchar then begin
               gfilefn('p7_rdc  ', f, y, false);
               y.typ := tchar
            end else if x.typ = treal then begin
               y.typ := treal;
               gfilefn('p7_rdr  ', f, y, true)
            end else
               error(29);
            assign(x, y)
         end else if turbo then begin
            { Turbo's typed file: a record from or to a variable }
            if typs[f.typ].lo = 2 then error(29);
            if not (x.mode in [mglob, mlocal, mind]) then error(74);
            if x.typ <> typs[f.typ].base then
               if not compatible(x.typ, typs[f.typ].base) or
                  (typs[x.typ].size <> typs[typs[f.typ].base].size) then
                  error(29);
            if code <= 2 then gfilevar('p7_twr  ', f, x)
            else gfilevar('p7_trd  ', f, x)
         end else if code <= 2 then begin
            gfbuf(f, b);
            b.typ := typs[f.typ].base;
            assign(b, x);
            gfilecall('p7_put  ', f)
         end else begin
            gfbuf(f, b);
            b.typ := typs[f.typ].base;
            assign(x, b);
            gfilecall('p7_get  ', f)
         end;
         more := sy = scomma;
         if more then begin
            getsym;
            if code <= 2 then expression(x) else begin
               variable(x);
               threaten
            end
         end
      end;
      if paren then expect(srparen, 17);
      if code = 2 then gfilecall('p7_wln  ', f)
      else if code = 6 then gfilecall('p7_rdln ', f);
      { Turbo: a text device's FlushFunc at each statement's end }
      if turbo and text then gfilecall('p7_tend ', f);
      gfree(f);
      { Crt: WhereX and WhereY see the cursor from a statement's end }
      if crtused and (code <= 2) then gcallrt('p7_wend ');
      iocheck
   end else if (code = 3) or (code = 4) then begin
      expect(slparen, 16);
      if code = 3 then begin           { new }
         variable(x);
         if typs[x.typ].form <> fpointer then error(68)
      end else begin                   { dispose }
         expression(x);
         if typs[x.typ].form <> fpointer then error(68)
      end;
      t := typs[x.typ].base;
      objnew := false;
      if turbo and (sy = scomma) and (t <> 0) then
         objnew := typs[t].isobj;
      if objnew then begin
         { Turbo: new(p, Init(...)), dispose(p, Done) }
         getsym;
         needident;
         v := findfield(t);
         if v = 0 then error(65);
         if flds[v].meth = 0 then error(65);
         getsym;
         if code = 3 then begin
            if syms[flds[v].meth].val <> 1 then error(65);
            { p is given the object once it is built: the constructor
              and its arguments see p as it was }
            far := not (x.mode in [mglob, mlocal]);
            vt := x.typ;
            if far then begin
               gaddr(x);
               gprocsave(x, ps)
            end;
            gnewptr(y, typs[t].size, hasfile(t));
            y.typ := vt;
            gprocsave(y, ts);
            methodcall(ts, t, v, false, true, b);
            methcalled := false;
            gnewfail(b, ts, l);      { Fail: disposed of, nil }
            glabel(l);
            if far then begin
               gtempload(ps, x);
               x.mode := mind;
               x.adr := 0;
               x.typ := vt
            end;
            gtempload(ts, y);
            y.typ := vt;
            gstore(x, y)
         end else begin
            if syms[flds[v].meth].val <> 2 then error(65);
            gload(x);
            gprocsave(x, ts);
            methodcall(ts, t, v, false, false, b);
            gdisptemp(ts)
         end
      end else begin
      { variant tags: the whole record is used }
      while sy = scomma do begin
         getsym;
         constant(t, v)
      end;
      { 0 for nil, and for Turbo's pointer }
      t := typs[x.typ].base;
      v := 0;
      objnew := false;
      if t <> 0 then begin
         v := typs[t].size;
         objnew := hasfile(t)
      end;
      if code = 3 then gnew(x, v, objnew) else gdispose(x, v, objnew)
      end;
      expect(srparen, 17)
   end else if code = 11 then begin    { page }
      if sy = slparen then begin
         getsym;
         filearg(f);
         expect(srparen, 17)
      end else
         designator(outputsym, f);
      if not istext(f.typ) then error(83);
      gfilecall('p7_page ', f);
      gfree(f)
   end else if (code = 14) or (code = 15) then begin   { inc, dec }
      expect(slparen, 16);
      variable(x);
      { an ordinal, or BP 7's PChar }
      if not isordinal(x.typ) and not ischarptr(x.typ) then error(43);
      if x.novar then error(74);
      { its address first, so the amount's registers come after }
      gaddr(x);
      x.mode := mind;
      x.adr := 0;
      if sy = scomma then begin
         getsym;
         expression(y);
         if host(y.typ) <> tint then error(30);
         if y.mode <> mconst then gload(y)
      end else
         mkconst(y, tint, 1);
      v := 1;
      t := 0;
      if isordinal(x.typ) then
         if typs[x.typ].form in [fbool, fenum] then
            bounds(x.typ, v, t)
         else if (typs[x.typ].form = fsubr) and
                 (stdint(typs[x.typ].lo, typs[x.typ].hi) <> x.typ) then
            bounds(x.typ, v, t);
      { with $R+ a subrange's or enumeration's new value is checked }
      gincrc(x, y, code = 14, v, t);
      expect(srparen, 17)
   end else if (code = 19) or (code = 20) then begin  { insert, delete }
      expect(slparen, 16);
      if code = 19 then begin
         expression(x);
         if not strish(x) then error(29);
         tostr(x);
         expect(scomma, 56)
      end;
      variable(f);
      if not istp(f.typ) then error(29);
      expect(scomma, 56);
      expression(y);
      if host(y.typ) <> tint then error(30);
      gload(y);
      if code = 19 then gstrins(x, f, y, typs[f.typ].hi)
      else begin
         expect(scomma, 56);
         expression(b);
         if host(b.typ) <> tint then error(30);
         gload(b);
         gstrdel(f, y, b)
      end;
      expect(srparen, 17)
   end else if code = 21 then begin    { str(x: w: d, s) }
      expect(slparen, 16);
      expression(x);
      text := x.typ = treal;
      if not text and (host(x.typ) <> tint) then error(29);
      gload(x);
      if sy = scolon then begin
         getsym;
         expression(y);
         if host(y.typ) <> tint then error(30)
      end else if text then
         mkconst(y, tint, 17)
      else
         mkconst(y, tint, 0);
      gload(y);
      if text then begin
         if sy = scolon then begin
            getsym;
            expression(b);
            if host(b.typ) <> tint then error(30)
         end else
            mkconst(b, tint, -maxint);
         gload(b)
      end;
      expect(scomma, 56);
      variable(f);
      if not istp(f.typ) then error(29);
      gstrstr(x, y, b, f, typs[f.typ].hi, text);
      expect(srparen, 17)
   end else if code = 22 then begin    { val(s, v, code) }
      expect(slparen, 16);
      expression(x);
      if not strish(x) then error(29);
      tostr(x);
      expect(scomma, 56);
      variable(y);
      text := y.typ = treal;
      if not text and (host(y.typ) <> tint) then error(29);
      gaddr(y);
      y.mode := mind;
      y.adr := 0;
      expect(scomma, 56);
      variable(b);
      if host(b.typ) <> tint then error(29);
      gaddr(b);
      b.mode := mind;
      b.adr := 0;
      gval(x, y, b, text);
      expect(srparen, 17)
   end else if (code >= 23) and (code <= 32) then begin
      { Turbo's file procedures }
      expect(slparen, 16);
      filearg(f);
      if (code = 25) or (code = 28) then begin
         if not istext(f.typ) then error(83)
      end else if code >= 29 then
         if istext(f.typ) then error(131);
      if (code = 23) or (code = 27) then begin    { assign, rename }
         expect(scomma, 56);
         expression(s);
         if not strish(s) then error(108);
         tostr(s);
         if code = 23 then gfilestr2('p7_asgn ', f, s)
         else gfilestr2('p7_ren  ', f, s)
      end else if code = 29 then begin            { seek(f, n) }
         expect(scomma, 56);
         expression(y);
         if host(y.typ) <> tint then error(30);
         gload(y);
         gfileint('p7_seek ', f, y)
      end else if (code = 30) or (code = 31) then begin
         { blockread, blockwrite(f, buf, count [, result]) }
         expect(scomma, 56);
         variable(x);
         gaddr(x);
         expect(scomma, 56);
         expression(y);
         if host(y.typ) <> tint then error(30);
         gload(y);
         if sy = scomma then begin
            getsym;
            variable(b);
            if host(b.typ) <> tint then error(29);
            gaddr(b);
            b.mode := mind;
            b.adr := 0
         end else
            mkconst(b, tint, 0);
         if code = 30 then gblock('p7_blkrd', f, x, y, b)
         else gblock('p7_blkwr', f, x, y, b)
      end else if code = 24 then gfilecall('p7_close', f)
      else if code = 25 then gfilecall('p7_apnd ', f)
      else if code = 26 then gfilecall('p7_erase', f)
      else if code = 28 then gfilecall('p7_flush', f)
      else gfilecall('p7_trnc ', f);
      gfree(f);
      expect(srparen, 17);
      if code <> 23 then iocheck
   end else if (code >= 33) and (code <= 36) then begin
      { GetMem(p, n), FreeMem(p, n), Mark(p), Release(p) }
      expect(slparen, 16);
      variable(x);
      if typs[x.typ].form <> fpointer then error(68);
      gaddr(x);
      if code <= 34 then begin
         expect(scomma, 56);
         expression(y);
         if host(y.typ) <> tint then error(30);
         gload(y)
      end else
         mkconst(y, tint, 0);
      if code = 33 then gheap('p7_getm ', x, y)
      else if code = 34 then gheap('p7_freem', x, y)
      else if code = 35 then gheap('p7_mark ', x, y)
      else gheap('p7_rels ', x, y);
      expect(srparen, 17)
   end else if code = 37 then begin    { Move(src, dst, n) }
      expect(slparen, 16);
      variable(x);
      gaddr(x);
      expect(scomma, 56);
      variable(y);
      gaddr(y);
      expect(scomma, 56);
      expression(b);
      if host(b.typ) <> tint then error(30);
      gload(b);
      gmove(x, y, b);
      expect(srparen, 17)
   end else if code = 38 then begin    { FillChar(x, n, v) }
      expect(slparen, 16);
      variable(x);
      gaddr(x);
      expect(scomma, 56);
      expression(y);
      if host(y.typ) <> tint then error(30);
      gload(y);
      expect(scomma, 56);
      expression(b);
      { any ordinal value: a byte, a char, a boolean }
      if not isordinal(b.typ) then error(30);
      gload(b);
      gfill(x, y, b);
      expect(srparen, 17)
   end else if code = 49 then begin
      { Turbo's RunError [(code)] }
      if sy = slparen then begin
         getsym;
         expression(x);
         if host(x.typ) <> tint then error(30);
         expect(srparen, 17)
      end else
         mkconst(x, tint, 0);
      grunerror(x)
   end else if code = 48 then begin
      { Turbo's Fail: a constructor gives up, its result false }
      if active[level] = 0 then error(124);
      if syms[active[level]].val <> 1 then error(124);
      gsetresult(0);
      gjump(exitlab[level])
   end else if (code >= 43) and (code <= 45) then begin
      { ChDir, MkDir, RmDir(s) }
      expect(slparen, 16);
      expression(x);
      if not strish(x) then error(108);
      tostr(x);
      if code = 43 then gstrrt('p7_chdir', x)
      else if code = 44 then gstrrt('p7_mkdir', x)
      else gstrrt('p7_rmdir', x);
      if iochk then giochk;
      expect(srparen, 17)
   end else if code = 46 then begin
      { GetDir(drive, s) }
      expect(slparen, 16);
      expression(y);
      if host(y.typ) <> tint then error(30);
      gload(y);
      expect(scomma, 56);
      variable(x);
      if not istp(x.typ) then error(29);
      ggetdir(y, x, typs[x.typ].hi);
      expect(srparen, 17)
   end else if code = 47 then begin
      { SetTextBuf(f, buf [, size]): the run-time buffers on its own }
      expect(slparen, 16);
      variable(x);
      if not isfile(x.typ) then error(29);
      gfree(x);
      expect(scomma, 56);
      variable(y);
      gfree(y);
      if sy = scomma then begin
         getsym;
         expression(y);
         gfree(y)
      end;
      expect(srparen, 17)
   end else if (code = 39) or (code = 40) then begin
      { BP 7's break, continue }
      if looptop = 0 then error(121);
      if code = 39 then gloopjump(lbrk[looptop], ldep[looptop])
      else gloopjump(lcont[looptop], ldep[looptop])
   end else if (code = 41) or (code = 42) then begin
      { BP 7's Include(s, e), Exclude(s, e) }
      expect(slparen, 16);
      variable(x);
      if typs[x.typ].form <> fset then error(75);
      expect(scomma, 56);
      expression(y);
      if not compatible(y.typ, typs[x.typ].base) then error(29);
      gload(y);
      setelem(y);
      if code = 41 then gsetelem('p7_sadd ', x, y)
      else gsetelem('p7_sdel ', x, y);
      expect(srparen, 17)
   end else if code = 16 then          { halt [(code)] }
      haltargs
   else if code = 17 then          { exit: to the epilogue }
      gjump(exitlab[level])
   else if code = 18 then begin        { randomize }
      designator(randsym, x);
      grandomize(x)
   end else if (code = 12) or (code = 13) then begin   { pack, unpack }
      expect(slparen, 16);
      if code = 12 then begin
         variable(x);                  { pack(a, i, z) }
         packindex(x, b);
         expect(scomma, 56);
         variable(y);
         if typs[y.typ].form <> farray then error(87);
         if typs[x.typ].cf or typs[y.typ].cf then
            packconf(x, y, b, true)
         else begin
            t := packcheck(x, y);
            v := elsize(x.typ);
            packelem(x, b, t);
            gpack(x, y, t, v, elsize(y.typ))
         end
      end else begin
         variable(y);                  { unpack(z, a, i) }
         if typs[y.typ].form <> farray then error(87);
         expect(scomma, 56);
         variable(x);
         if typs[x.typ].cf or typs[y.typ].cf then begin
            packindex(x, b);
            packconf(x, y, b, false)
         end else begin
            t := packcheck(x, y);
            v := elsize(x.typ);
            packindex(x, b);
            packelem(x, b, t);
            gpack(y, x, t, elsize(y.typ), v)
         end
      end;
      expect(srparen, 17)
   end else begin                      { reset rewrite get put }
      if turbo and (code >= 9) then error(132);
      expect(slparen, 16);
      filearg(f);
      if extend and ((code = 7) or (code = 8)) and (sy = scomma)
      then begin
         { Pascal/VS: reset(f, name), rewrite(f, name) }
         getsym;
         expression(s);
         if not isstring(s.typ) then error(108);
         gfname(f, s)
      end;
      if turbo and (typs[f.typ].lo = 2) and (code <= 8) then begin
         { Turbo's untyped file: its record size, 128 unless given }
         if sy = scomma then begin
            getsym;
            expression(s);
            if host(s.typ) <> tint then error(30)
         end else
            mkconst(s, tint, 128);
         gload(s);
         if code = 7 then gfileopenr('p7_reset', f, s)
         else gfileopenr('p7_rwrt ', f, s)
      end else if code = 7 then
         gfileopen('p7_reset', f, typs[typs[f.typ].base].size,
                   istext(f.typ))
      else if code = 8 then
         gfileopen('p7_rwrt ', f, typs[typs[f.typ].base].size,
                   istext(f.typ))
      else if code = 9 then
         gfilecall('p7_get  ', f)
      else
         gfilecall('p7_put  ', f);
      gfree(f);
      expect(srparen, 17);
      iocheck
   end
end;

{ statement sequences, for the rules of goto (ISO 6.8.1): a label must
  be on a statement of a sequence that contains the goto, and a goto out
  of a routine must reach the outermost sequence of the target's block }
procedure openseq;
begin
   if seqtop = seqmax then error(48);
   seqtop := seqtop + 1;
   seqparent[seqtop] := curseq;
   seqd[seqtop] := stmtdepth;
   curseq := seqtop
end;

procedure closeseq;
begin
   curseq := seqparent[curseq]
end;

{ sequence a is b or contains it }
function encloses(a, b: integer): boolean;
var
   done: boolean;
begin
   done := false;
   while not done do
      if b = 0 then done := true
      else if b = a then done := true
      else b := seqparent[b];
   encloses := (b = a) and (a <> 0)
end;

{ label l is defined in sequence q: the gotos that came first must
  agree }
procedure labeldefined(l, q: integer);
var
   k: integer;
begin
   labs[l].seq := q;
   k := 1;
   while k <= pendtop do
      if pendlab[k] = l then begin
         if pendseq[k] = 0 then begin
            if q <> blockseq[labs[l].lev] then error(97)
         end else if not encloses(q, pendseq[k]) then
            error(97);
         pendlab[k] := pendlab[pendtop];
         pendseq[k] := pendseq[pendtop];
         pendtop := pendtop - 1
      end else
         k := k + 1
end;

{ ------------------------------------------------- Turbo's asm blocks }

{ the word at ch: idbuf has it in lower case, w as written }
procedure asmword(var w: idname);
begin
   idlen := 0;
   while isletter[ch] or isdigit[ch] or (ch = '_') do begin
      if idlen = maxidlen then error(7);
      idlen := idlen + 1;
      w[idlen] := ch;
      idbuf[idlen] := lower[ch];
      nextch
   end
end;

{ the variable, record or object type t's fields named after it, .f.g:
  their offsets added to off, t the last one's type }
procedure asmfields(var t, off: integer);
var
   f: integer;
   w: idname;
begin
   while ch = '.' do begin
      nextch;
      asmword(w);
      if typs[t].form <> frecord then error(66);
      f := findfield(t);
      if f = 0 then error(65);
      off := off + flds[f].off;
      t := flds[f].typ
   end
end;

{ asm ... end: SLOW-32 assembly (or the target's), its lines written
  through as they are, the first word of each instruction its
  mnemonic.  Later words that are Pascal's names become references:
  a variable of this routine or a static one (and .field after it), a
  constant's value, a routine's label, a type's size (or a field's
  offset), a function's own name its result; rN is a register.
  @name is the block's own label.  Comments are Pascal's, and # runs
  to the end of the line; ; separates instructions.  The statement
  may use r1 to r28 and r31, and leaves sp and fp as they were. }
procedure asmblock;
var
   b, line, s, off, t, v, d, k: integer;
   first, done, reg, pct: boolean;
   w: idname;
   c: char;
begin
   b := gasmbegin;
   pct := false;
   line := lineno;
   first := true;
   done := false;
   while not done do begin
      if atend then error(1);
      if lineno <> line then begin
         gasmeol;
         line := lineno;
         first := true
      end;
      if ch = ' ' then begin
         { blanks: one, between words of an instruction }
         while (ch = ' ') and (lineno = line) and not atend do nextch;
         if not first then gasmspace
      end else if ch = '{' then begin
         while (ch <> '}') and not atend do nextch;
         nextch
      end else if ch = '(' then begin
         nextch;
         if ch = '*' then begin
            nextch;
            repeat
               while (ch <> '*') and not atend do nextch;
               nextch
            until (ch = ')') or atend;
            nextch
         end else
            gasmchar('(')
      end else if ch = ';' then begin
         gasmeol;
         first := true;
         nextch
      end else if ch = '#' then begin
         while (lineno = line) and not atend do nextch
      end else if (ch = '"') or (ch = '''') then begin
         { a string, '...' or "...", written as it is: S/370's C'..',
           X'..' and =F'..' among them }
         c := ch;
         repeat
            gasmchar(ch);
            nextch
         until (ch = c) or (lineno <> line) or atend;
         gasmchar(c);
         nextch
      end else if ch = '@' then begin
         nextch;
         asmword(w);
         if idlen = 0 then error(2);
         gasmlabel(b);
         first := false
      end else if ch = '$' then begin
         { a Turbo hexadecimal number, made decimal }
         nextch;
         v := 0;
         while isdigit[ch] or (lower[ch] >= 'a') and
               (lower[ch] <= 'f') do begin
            if isdigit[ch] then d := ord(ch) - ord('0')
            else d := ord(lower[ch]) - ord('a') + 10;
            if v > (maxint - d) div 16 then error(3);
            v := v * 16 + d;
            nextch
         end;
         gasmnum(v)
      end else if isletter[ch] or (ch = '_') then begin
         asmword(w);
         reg := (idbuf[1] = 'r') and (idlen >= 2) and (idlen <= 3);
         for k := 2 to idlen do
            if reg then reg := isdigit[idbuf[k]];
         s := 0;
         if (idlen = 3) and (idbuf[1] = 'e') and (idbuf[2] = 'n') and
            (idbuf[3] = 'd') then
            done := true
         else if not first and not reg and not pct then s := lookup;
         pct := false;
         if done then
         else if s = 0 then begin
            { a mnemonic, a register, the assembler's own name }
            for k := 1 to idlen do gasmchar(w[k]);
            first := false
         end else if syms[s].cls = cconst then begin
            if not isordinal(syms[s].typ) then error(28);
            gasmnum(syms[s].val)
         end else if syms[s].cls = cvar then begin
            off := 0;
            t := syms[s].typ;
            asmfields(t, off);
            if (syms[s].lev <> 0) and (syms[s].lev <> level) then
               error(119);
            gasmmem(syms[s].lev, syms[s].adr, off)
         end else if (syms[s].cls = cproc) or (syms[s].cls = cfunc)
         then begin
            if funcactive(s) then begin
               { the function's result }
               if istp(syms[s].typ) then error(119);
               if syms[s].lev + 1 <> level then error(119);
               syms[s].resset := true;
               gasmmem(level, gresultslot, 0)
            end else
               gasmproc(s)
         end else if syms[s].cls = ctype then begin
            t := syms[s].typ;
            off := 0;
            if ch = '.' then begin
               asmfields(t, off);
               gasmnum(off)
            end else
               gasmnum(typs[t].size)
         end else
            error(119)
      end else if isdigit[ch] then begin
         while isdigit[ch] or isletter[ch] do begin
            gasmchar(ch);
            nextch
         end
      end else begin
         { the word after % is the assembler's: %hi, %lo }
         pct := ch = '%';
         gasmchar(ch);
         nextch
      end
   end;
   gasmend;
   getsym
end;

{ Turbo's label named by an identifier: made its number, past 9999,
  as if that were written }
function labident: boolean;
var
   s: integer;
begin
   labident := false;
   if turbo and (sy = sident) then begin
      s := lookup;
      if s > 0 then
         if syms[s].cls = clabel then begin
            ival := syms[s].val;
            sy := snumber;
            labident := true
         end
   end
end;

{ whether a goto awaits label i }
function labused(i: integer): boolean;
var
   k: integer;
   r: boolean;
begin
   r := false;
   for k := 1 to pendtop do
      if pendlab[k] = i then r := true;
   labused := r
end;

{ a loop opens: BP 7's break goes to brk, continue to cont }
procedure openloop(brk, cont: integer);
begin
   if looptop = loopmax then error(48);
   looptop := looptop + 1;
   lbrk[looptop] := brk;
   lcont[looptop] := cont;
   ldep[looptop] := gtempmark
end;

{ x := expression, or (Turbo) x a procedural variable: its routine
  called, or given a routine }
procedure assignto(var x: item);
var
   y: item;
begin
   if methcalled then begin
      { a method called: a procedure, or a function for its effect }
      methcalled := false;
      if methfunc then gfree(x)
   end
   else if turbo and (typs[x.typ].form = fproc) and
           (sy <> sbecomes) then
      callvar(x)
   else begin
      expect(sbecomes, 15);
      if turbo and (typs[x.typ].form = fproc) then
         procvalue(y, x.typ)
      else
         expression(y);
      assign(x, y)
   end
end;

procedure statement;
var
   s, l, ltop, lend, lhit, lnext, labpc, first, t, v, w, i, mark, nwith,
   regs, caseline: integer;
   x, y, a, b: item;
   up, done, more, pseudo, other, found: boolean;
begin
   mark := gtempmark;
   regs := gregs;
   methcalled := false;
   stmtdepth := stmtdepth + 1;
   pseudo := false;
   if not labident and (sy = snumber) and (ival > 9999) then error(41);
   if sy = snumber then begin
      l := findlab(ival);
      if l = 0 then error(38);
      if labs[l].defined then error(39);
      labs[l].defined := true;
      glabelstmt(labs[l].alab);
      if stmtdepth <> seqd[curseq] + 1 then begin
         { not a statement of a sequence: only gotos inside it reach
           it }
         openseq;
         pseudo := true
      end;
      labeldefined(l, curseq);
      getsym;
      expect(scolon, 14)
   end;
   if turbo and (sy = sasm) then
      asmblock
   else if turbo and (sy = sinherited) then begin
      inherited(x);
      assignto(x)
   end else if turbo and (sy = sat) then begin
      { Turbo: @f := p, a procedural variable given as a pointer }
      getsym;
      variable(x);
      if typs[x.typ].form <> fproc then error(29);
      x.typ := tptr;
      expect(sbecomes, 15);
      expression(y);
      assign(x, y)
   end else
   if sy = sident then begin
      astarget := true;
      found := withfield(x);
      astarget := false;
      if found then begin
         selectors(x);
         assignto(x)
      end else if not turbo and extend and isdirective('halt     ')
                  and (lookup = 0) then begin
         { E+: halt, unless the program has a halt of its own }
         getsym;
         haltargs
      end else if extend and isdirective('otherwise') and (lookup = 0)
      then
         { E+: the empty statement of the case constant before }
      else begin
         s := declared;
         getsym;
         if syms[s].cls = cvar then begin
            if syms[s].isconstpar and (sy <> speriod) then error(122);
            designator(s, x);
            threaten;
            assignto(x)
         end else if turbo and (syms[s].cls = ctype) and
                     (sy = slparen) then begin
            { Turbo: a variable seen as another type, assigned }
            varcast(syms[s].typ, x);
            assignto(x)
         end else if turbo and (syms[s].cls = ctype) and
                     (sy = speriod) then begin
            { Turbo: an ancestor's method on Self }
            typemethod(syms[s].typ, x);
            assignto(x)
         end else if turbo and (syms[s].cls = cfunc) and
                     (sy <> sbecomes) and (sy <> slbrack) then begin
            { BP 7's extended syntax: a function called for its effect,
              its result dropped }
            call(s, x);
            gfree(x)
         end else if syms[s].cls = cfunc then begin
            { the result of a function whose body this is in }
            if syms[s].lev + 1 > level then error(54);
            if active[syms[s].lev + 1] <> s then error(54);
            syms[s].resset := true;
            x.mode := mlocal;
            x.lev := syms[s].lev + 1;
            x.adr := gresultslot;
            x.typ := syms[s].typ;
            x.r := 0;
            x.pk := false;
            if istp(x.typ) then begin
               { a Turbo string result: through the hidden word }
               x.adr := gparadr(syms[s].nw - 1, syms[s].nw);
               gderef(x)
            end;
            { Turbo: F[i] := c, a character of a string result }
            if turbo and (sy = slbrack) then selectors(x);
            expect(sbecomes, 15);
            expression(y);
            assign(x, y)
         end else if syms[s].cls = cproc then
            call(s, x)
         else if syms[s].cls = cstdproc then
            stdproc(syms[s].val)
         else
            error(60)
      end
   end else if sy = sbegin then begin
      getsym;
      openseq;
      statement;
      while sy = ssemicolon do begin
         getsym;
         statement
      end;
      closeseq;
      expect(send, 23)
   end else if sy = sif then begin
      getsym;
      condition(x);
      expect(sthen, 19);
      lnext := gnewlabel;
      gfjump(x, lnext);
      statement;
      if sy = selse then begin
         lend := gnewlabel;
         gjump(lend);
         glabel(lnext);
         getsym;
         statement;
         glabel(lend)
      end else
         glabel(lnext)
   end else if sy = swhile then begin
      getsym;
      ltop := gnewlabel;
      lend := gnewlabel;
      glabel(ltop);
      condition(x);
      expect(sdo, 20);
      gfjump(x, lend);
      openloop(lend, ltop);
      statement;
      looptop := looptop - 1;
      gjump(ltop);
      glabel(lend)
   end else if sy = srepeat then begin
      getsym;
      ltop := gnewlabel;
      { BP 7's break and continue have labels of their own here (only
        Turbo's: ISO's code keeps its numbering) }
      lend := 0;
      l := 0;
      if turbo then begin
         lend := gnewlabel;
         l := gnewlabel
      end;
      glabel(ltop);
      labpc := gpc;
      openloop(lend, l);
      openseq;
      statement;
      while sy = ssemicolon do begin
         getsym;
         statement
      end;
      closeseq;
      looptop := looptop - 1;
      expect(suntil, 24);
      if turbo then glabel(l);
      condition(x);
      gbackfjump(x, ltop, labpc);
      if turbo then glabel(lend)
   end else if sy = sfor then begin
      getsym;
      needident;
      if withfield(x) then error(52);
      s := declared;
      if syms[s].cls <> cvar then error(34);
      { Turbo's may be a global too, and may be threatened }
      { a parameter is not the block's variable (ISO 6.8.3.9); TP 5.5
        takes a value parameter, and refuses a var one (error 97) }
      if (syms[s].lev <> level) and not (turbo and (syms[s].lev = 0))
         or syms[s].isvarpar or syms[s].isparam and not turbo then
         error(52);
      if not isordinal(syms[s].typ) then error(43);
      if syms[s].threat and not turbo then error(91);
      getsym;
      designator(s, x);
      threaten;
      expect(sbecomes, 15);
      forbound(x.typ, a);
      up := sy = sto;
      if not up and (sy <> sdownto) then error(21);
      getsym;
      forbound(x.typ, b);
      expect(sdo, 20);
      lend := gnewlabel;
      ltop := gnewlabel;
      if (typs[x.typ].form = fsubr) and not turbo then
         gforbegin(x, a, b, up, lend, true, typs[x.typ].lo,
                   typs[x.typ].hi)
      else
         gforbegin(x, a, b, up, lend, false, 0, 0);
      glabel(ltop);
      if fortop = formax then error(48);
      fortop := fortop + 1;
      forvars[fortop] := s;
      l := 0;
      if turbo then l := gnewlabel;
      openloop(lend, l);
      statement;
      looptop := looptop - 1;
      fortop := fortop - 1;
      if turbo then glabel(l);
      gforend(x, a, up, ltop, lend)
   end else if sy = scase then begin
      getsym;
      ordinal(x);
      caseline := prevline;
      expect(sof, 22);
      lend := gnewlabel;
      first := casetop + 1;
      repeat
         { Pascal/VS's otherwise, Turbo's else }
         other := extend and isdirective('otherwise') or
                  turbo and (sy = selse);
         if not other then begin
            lhit := gnewlabel;
            lnext := gnewlabel;
            repeat
               constant(t, v);
               if not isordinal(t) then error(29);
               if not compatible(t, x.typ) then error(29);
               if turbo then begin
                  { Turbo's labels may repeat and overlap: the first
                    that matches is taken; lo..hi a range, empty if
                    hi < lo }
                  if sy = sdotdot then begin
                     getsym;
                     constant(t, w);
                     if not compatible(t, x.typ) then error(29);
                     if w >= v then gcaserange(x.r, v, w, lhit)
                  end else
                     gcasetest(x.r, v, lhit)
               end else begin
                  for i := first to casetop do
                     if casev[i] = v then error(57);
                  if casetop = casemax then error(133);
                  casetop := casetop + 1;
                  casev[casetop] := v;
                  gcasetest(x.r, v, lhit)
               end;
               done := sy <> scomma;
               if not done then getsym
            until done;
            expect(scolon, 14);
            gjump(lnext);
            glabel(lhit);
            statement;
            gjump(lend);
            glabel(lnext);
            more := sy = ssemicolon;
            if more then begin
               getsym;
               more := sy <> send
            end else
               { Pascal/VS: no ";" needed before otherwise }
               more := extend and isdirective('otherwise') or
                       turbo and (sy = selse)
         end
      until other or not more;
      if other then begin
         { the statements up to end, where no constant matched }
         getsym;
         openseq;
         statement;
         while sy = ssemicolon do begin
            getsym;
            statement
         end;
         closeseq
      end else if not turbo then begin { Turbo: it does nothing }
         { the error is the selector's, not the last constant's }
         l := prevline;
         prevline := caseline;
         gcaseerror;
         prevline := l
      end;
      glabel(lend);
      expect(send, 23);
      freereg(x.r);
      casetop := first - 1
   end else if sy = sgoto then begin
      getsym;
      if labident then ;
      if sy <> snumber then error(41);
      i := 0;
      l := labtop;
      while l > 0 do
         if labs[l].num = ival then begin
            i := l;
            l := 0
         end else
            l := l - 1;
      if i = 0 then error(38);
      if labs[i].defined then begin
         if labs[i].lev = level then begin
            if not encloses(labs[i].seq, curseq) then error(97)
         end else if labs[i].seq <> blockseq[labs[i].lev] then
            error(97)
      end else begin
         if pendtop = pendmax then error(42);
         pendtop := pendtop + 1;
         pendlab[pendtop] := i;
         if labs[i].lev = level then pendseq[pendtop] := curseq
         else pendseq[pendtop] := 0
      end;
      if labs[i].lev = level then gjump(labs[i].alab)
      else if turbo then error(111)
      else gnonlocal(labs[i].alab, labs[i].lev, framelow[labs[i].lev],
                     framedyn[labs[i].lev]);
      getsym
   end else if sy = swith then begin
      getsym;
      nwith := 0;
      repeat
         variable(x);
         if typs[x.typ].form <> frecord then error(66);
         gselectable(x);
         gwith(x);
         if withtop = withmax then error(71);
         withtop := withtop + 1;
         withs[withtop] := x;
         withtyp[withtop] := x.typ;
         withself[withtop] := 0;
         nwith := nwith + 1;
         done := sy <> scomma;
         if not done then getsym
      until done;
      expect(sdo, 20);
      statement;
      for i := 1 to nwith do begin
         gfree(withs[withtop]);
         withtop := withtop - 1
      end
   end;
   if pseudo then closeseq;
   stmtdepth := stmtdepth - 1;
   grelease(mark);
   if gregs <> regs then error(99)
end;

{ ------------------------------------------------------- declarations }

procedure labelpart;
var
   done: boolean;
   s: integer;
begin
   getsym;
   repeat
      if turbo and (sy = sident) then begin
         { Turbo's label may be an identifier }
         s := enter(clabel);
         syms[s].val := 10000 + s;
         ival := syms[s].val;
         sy := snumber
      end else if ival > 9999 then error(41);
      if sy <> snumber then error(41);
      if findlab(ival) <> 0 then error(39);
      if labtop = labmax then error(42);
      labtop := labtop + 1;
      labs[labtop].num := ival;
      labs[labtop].lev := level;
      labs[labtop].alab := gnewlabel;
      labs[labtop].defined := false;
      getsym;
      done := sy <> scomma;
      if not done then getsym
   until done;
   expect(ssemicolon, 12)
end;

{ A typed constant's value of type t, as data at the generator's
  current place: Turbo's (1, 2, 3) for an array, (f: v; g: w) for a
  record, [ ... ] for a set, nil, a string for an array of char }
{ whether the identifier at hand is the PC's Ofs }
function isofs: boolean;
begin
   isofs := (idlen = 3) and (idbuf[1] = 'o') and (idbuf[2] = 'f') and
            (idbuf[3] = 's')
end;

procedure tcvalue(t: integer);
var
   i, n, v, vt, f, pos, lo2, hi2: integer;
   bits: setbits;
   more: boolean;

   { a record's bytes from pos up to upto: zeros, but an object's link
     to its table, which TP's typed constants have set }
   procedure fillto(upto: integer);
   begin
      if typs[t].isobj and (typs[t].vmtoff >= pos) and
         (typs[t].vmtoff < upto) then begin
         gdataspace(typs[t].vmtoff - pos);
         gdatavmt(t);
         pos := typs[t].vmtoff + scalarsize
      end;
      gdataspace(upto - pos);
      pos := upto
   end;

begin
   if istp(t) then begin
      { Turbo's string: its length, its characters, then zeros; any
        string constant, joined by + }
      cstrexpr(vt, v);
      if istp(vt) then n := 0
      else if host(vt) = tchar then n := 1
      else n := typs[vt].hi;
      { one too long is cut, as in an assignment }
      if n > typs[t].hi then n := typs[t].hi;
      gdatum(1, n);
      if (n = 1) and (host(vt) = tchar) then gdatum(1, v)
      else
         for i := 1 to n do gdatum(1, gchar(parpool[v + i - 1]));
      gdataspace(typs[t].hi - n)
   end else if typs[t].form = farray then begin
      n := typs[t].hi - typs[t].lo + 1;
      if (sy = sstring) and (host(typs[t].base) = tchar) then begin
         { BP 7: a zero-based one may be given fewer, #0s after }
         if (strlen > n) or (strlen < n) and
            not (turbo and (typs[t].lo = 0)) then error(53);
         for i := 1 to strlen do gdatum(1, gchar(strbuf[i]));
         gdataspace(n - strlen);
         getsym
      end else begin
         expect(slparen, 16);
         for i := 1 to n do begin
            tcvalue(typs[t].base);
            if i < n then expect(scomma, 56)
         end;
         expect(srparen, 17)
      end
   end else if typs[t].form = frecord then begin
      expect(slparen, 16);
      pos := 0;
      more := sy = sident;
      while more do begin
         f := findfield(t);
         if f = 0 then error(34);
         if flds[f].off < pos then error(34);
         getsym;
         expect(scolon, 14);
         fillto(flds[f].off);
         tcvalue(flds[f].typ);
         pos := flds[f].off + typs[flds[f].typ].size;
         more := sy = ssemicolon;
         if more then begin
            getsym;
            more := sy = sident
         end
      end;
      expect(srparen, 17);
      fillto(typs[t].size)
   end else if typs[t].form = fset then begin
      expect(slbrack, 16);
      for i := 0 to setmax do bits[i] := false;
      if sy <> srbrack then
         repeat
            constant(vt, lo2);
            hi2 := lo2;
            if sy = sdotdot then begin
               getsym;
               constant(vt, hi2)
            end;
            if not compatible(vt, typs[t].base) then error(29);
            if (lo2 < 0) or (hi2 > setmax) then error(63);
            for i := lo2 to hi2 do bits[i] := true;
            more := sy = scomma;
            if more then getsym
         until not more;
      expect(srbrack, 16);
      gdataset(bits)
   end else if (typs[t].form = fproc) and turbo then begin
      { Turbo: a procedural constant, a routine or nil }
      if sy = snil then begin
         gdatum(scalarsize, 0);
         getsym
      end else begin
         v := declared;
         if not (syms[v].cls in [cproc, cfunc]) or (syms[v].lev <> 0)
         then error(28);
         gdataaddr(0, v, 0);
         getsym
      end
   end else if ischarptr(t) and ((sy = sstring) or
                                 (sy = sident) and strstart) then begin
      { BP 7: a PChar's string, which comes after the constant }
      cstrexpr(vt, v);
      if pctop = pcmax then error(51);
      pctop := pctop + 1;
      pclab[pctop] := gnewlabel;
      pcat[pctop] := v;
      if istp(vt) then pclen[pctop] := 0
      else if host(vt) = tchar then pclen[pctop] := -1
      else pclen[pctop] := typs[vt].hi;
      gdataaddr(pclab[pctop], 0, 0)
   end else if (typs[t].form = fpointer) and turbo and (sy = sat) then
   begin
      { Turbo: @v, a global variable's address, or a routine's }
      getsym;
      v := declared;
      getsym;
      if (syms[v].cls = ctype) and (sy = speriod) then begin
         { @T.M: object type T's method M (a TStreamRec's Load,
           Store) }
         vt := syms[v].typ;
         if not typs[vt].isobj then error(117);
         getsym;
         needident;
         f := findfield(vt);
         if f = 0 then error(65);
         if flds[f].meth = 0 then error(65);
         gdataaddr(0, flds[f].meth, 0);
         getsym
      end else if (syms[v].cls = cvar) and (syms[v].lev = 0) then begin
         { @v, or @a[i] with constant indexes: an element's address }
         pos := 0;
         vt := syms[v].typ;
         while (sy = slbrack) and (typs[vt].form = farray) do begin
            repeat
               getsym;
               if typs[vt].form <> farray then error(67);
               constant(i, lo2);
               pos := pos + (lo2 - typs[vt].lo) *
                      typs[typs[vt].base].size;
               vt := typs[vt].base
            until sy <> scomma;
            expect(srbrack, 77)
         end;
         gdataaddr(syms[v].adr, 0, pos)
      end else if (syms[v].cls in [cproc, cfunc]) and
                  (syms[v].lev = 0) then
         gdataaddr(0, v, 0)
      else
         error(28)
   end else if (typs[t].form = fpointer) and turbo and (sy = sident) and
               isofs then begin
      { Ofs(TypeOf(T)^), TP's idiom for a TStreamRec's VmtLink: T's
        table, whose address p7's VmtLink holds }
      getsym;
      expect(slparen, 16);
      needident;
      v := lookup;
      if v = 0 then error(11);
      if not ((syms[v].cls = cstdfunc) and (syms[v].val = 39)) then
         error(123);
      getsym;
      expect(slparen, 16);
      v := declared;
      if syms[v].cls <> ctype then error(117);
      vt := syms[v].typ;
      if not typs[vt].isobj or (typs[vt].vmtoff < 0) then error(117);
      getsym;
      expect(srparen, 17);
      expect(sarrow, 68);
      expect(srparen, 17);
      gdatavmt(vt)
   end else if typs[t].form = fpointer then begin
      { Ptr(seg, ofs), the PC's, refused by name }
      if turbo and (sy = sident) then
         if lookup > 0 then
            if syms[lookup].cls = cpc then error(123);
      expect(snil, 28);
      gdatum(scalarsize, 0)
   end else begin
      constant(vt, v);
      if t = treal then begin
         if host(vt) = tint then v := gcrealint(v)
         else if vt <> treal then error(29);
         gdatareal(v)
      end else begin
         if not compatible(vt, t) then error(29);
         if typs[t].form = fsubr then
            if (v < typs[t].lo) or (v > typs[t].hi) then error(53);
         gdatum(typs[t].size, v)
      end
   end
end;

procedure constpart;
var
   s, t, v, i, k: integer;
begin
   getsym;
   repeat
      needident;
      s := enter(cconst);
      getsym;
      if turbo and (sy = scolon) then begin
         { Turbo's typed constant: a static variable, given its
           value; one in a routine keeps it from call to call }
         getsym;
         t := typeden;
         expect(seql, 18);
         syms[s].cls := cvar;
         syms[s].typ := t;
         syms[s].lev := 0;
         if not ininterface then syms[s].adr := gdatabegin
         else begin
            { a unit's: its data in the unit's own object, a user's
              copy unused }
            unitexport(s);
            if ownunit then syms[s].adr := gunitdata(s)
            else begin
               gquietdata(true);
               v := gdatabegin;
               syms[s].adr := -s
            end
         end;
         pctop := 0;
         tcvalue(t);
         gdataend;
         for k := 1 to pctop do begin
            gdatabegat(pclab[k]);
            if pclen[k] < 0 then gdatum(1, pcat[k]);
            for i := 0 to pclen[k] - 1 do
               gdatum(1, gchar(parpool[pcat[k] + i]));
            gdatum(1, 0);
            gdataend
         end;
         gquietdata(false)
      end else begin
         expect(seql, 18);
         constexpr(true, t, v);
         syms[s].typ := t;
         syms[s].val := v
      end;
      expect(ssemicolon, 12)
   until sy <> sident
end;

procedure typepart;
var
   s, k, i, first: integer;
begin
   getsym;
   intypepart := true;
   first := fwdtop + 1;
   repeat
      needident;
      s := enter(ctype);
      getsym;
      expect(seql, 18);
      deftype := s;
      syms[s].typ := typeden;
      deftype := 0;
      expect(ssemicolon, 12)
   until sy <> sident;
   intypepart := false;
   { pointer types naming a type declared later in this part }
   for k := first to fwdtop do begin
      idlen := fwdlen[k];
      for i := 1 to idlen do idbuf[i] := parpool[fwdname[k] + i - 1];
      s := lookup;
      if s = 0 then error(11);
      if syms[s].cls <> ctype then error(27);
      typs[fwdptr[k]].base := syms[s].typ
   end;
   fwdtop := first - 1
end;

procedure varpart(var nextadr: integer);
var
   s, first, lasts, t, k, i, at: integer;
   same: boolean;
begin
   getsym;
   repeat
      first := symtop + 1;
      needident;
      s := enter(cvar);
      getsym;
      while sy = scomma do begin
         getsym;
         needident;
         s := enter(cvar);
         getsym
      end;
      expect(scolon, 14);
      lasts := symtop;           { an enumeration's constants come
                                   after }
      t := typeden;
      at := 0;
      if turbo and isdirective('absolute ') then begin
         { Turbo: the variables lie where another does; at a real-mode
           address, segment:offset, they are the PC's }
         getsym;
         if sy = snumber then pcerror('absolute   ');
         at := declared;
         if syms[at].cls <> cvar then error(116);
         getsym
      end;
      for s := first to lasts do begin
         syms[s].typ := t;
         if at <> 0 then begin
            syms[s].adr := syms[at].adr;
            syms[s].lev := syms[at].lev;
            syms[s].isvarpar := syms[at].isvarpar;
            syms[s].alias := true
         end else if ininterface then begin
            { a unit's interface variable, named for its users }
            unitexport(s);
            syms[s].adr := gunitvar(s, galign(typs[t].size), ownunit)
         end else if level = 0 then begin
            syms[s].adr := gglobal(galign(typs[t].size));
            for k := 1 to pptop do
                  if pplen[k] = syms[s].len then begin
                     same := true;
                     for i := 0 to pplen[k] - 1 do
                        if parpool[ppname[k] + i] <>
                           pool[syms[s].name + i] then
                           same := false;
                     if same then begin
                        ppdecl[k] := true;
                        if isfile(t) then pplab[k] := syms[s].adr
                     end
                  end
         end else begin
            nextadr := nextadr - galign(typs[t].size);
            syms[s].adr := nextadr
         end
      end;
      expect(ssemicolon, 12)
   until sy <> sident
end;

procedure block(fsym: integer); forward;

{ a parameter of a procedure, into the symbol table again from pars }
procedure reenter(p: integer);
var
   k, n: integer;
begin
   idlen := pars[p].len;
   for k := 1 to idlen do idbuf[k] := parpool[pars[p].name + k - 1];
   if pars[p].kind = 2 then n := enter(cproc)
   else if pars[p].kind = 3 then n := enter(cfunc)
   else n := enter(cvar);
   syms[n].typ := pars[p].typ;
   syms[n].isvarpar := pars[p].isvar or typs[pars[p].typ].cf;
   syms[n].isconstpar := pars[p].isconst;
   syms[n].isparam := true;
   syms[n].adr := pars[p].slot;
   pars[p].sym := n;
   if pars[p].kind >= 2 then begin
      syms[n].isformal := true;
      syms[n].par := pars[p].sub;
      syms[n].npar := pars[p].nsub;
      syms[n].nw := pars[p].subnw
   end
end;

{ the formal parameter list of routine s, if any, and a function's
  result type: its parameters into the current scope, their entries into
  pars }
procedure formals;
var
   i, k, n, nw, t, first, lasts, p, nm, ln, c, d, st: integer;
   isvar, isproc, done, pk, iscon: boolean;
   plist: array [1..plistmax] of parrec;
   sf: packed array [1..4] of char;
begin
   n := 0;
   nw := 0;
   { a Turbo method's Self: a var parameter of its object type, first }
   st := selftyp;
   selftyp := 0;
   if st <> 0 then begin
      sf := 'self';
      idlen := 4;
      for k := 1 to 4 do idbuf[k] := sf[k];
      i := enter(cvar);
      syms[i].typ := st;
      syms[i].isvarpar := true;
      syms[i].isparam := true;
      n := 1;
      plist[1].sym := i;
      plist[1].typ := st;
      plist[1].isvar := true;
      plist[1].kind := 1;
      plist[1].sub := 0;
      plist[1].nsub := 0;
      plist[1].subnw := 0;
      plist[1].cfirst := false;
      plist[1].isconst := false;
      plist[1].slot := gparword(nw, 1, false);
      plist[1].name := keepname;
      plist[1].len := 4
   end;
   if sy = slparen then begin
      getsym;
      repeat
         isvar := sy = svar;
         if isvar then getsym;
         { BP 7's const parameter: a structured one by its address,
           not copied, and neither kind to be assigned }
         iscon := turbo and not isvar and (sy = sconst);
         if iscon then getsym;
         isproc := (sy = sprocedure) or (sy = sfunction);
         if isproc then begin
            { procedure name (its parameters) or function ...: type }
            k := ord(sy = sfunction);
            getsym;
            needident;
            if k = 1 then p := enter(cfunc) else p := enter(cproc);
            syms[p].isformal := true;
            nm := keepname;
            ln := idlen;
            getsym;
            openscope;
            level := level + 1;
            formals(p, k = 1);
            closescope;
            level := level - 1;
            if n = plistmax then error(86);
            n := n + 1;
            plist[n].sym := p;
            plist[n].typ := syms[p].typ;
            plist[n].isvar := false;
            plist[n].kind := 2 + k;
            plist[n].sub := syms[p].par;
            plist[n].nsub := syms[p].npar;
            plist[n].subnw := syms[p].nw;
            plist[n].cfirst := false;
            plist[n].isconst := false;
            plist[n].slot := gparword(nw, 2, false);
            plist[n].name := nm;
            plist[n].len := ln
         end else begin
            first := symtop + 1;
            needident;
            i := enter(cvar);
            getsym;
            while sy = scomma do begin
               getsym;
               needident;
               i := enter(cvar);
               getsym
            end;
            lasts := symtop;
            if turbo and iscon and (sy <> scolon) then begin
               { BP 7's untyped const parameter: by address, as an
                 untyped var one, not assigned }
               isvar := true;
               t := tvoid
            end else if turbo and isvar and (sy <> scolon) then
               { Turbo's untyped var parameter: any variable, used
                  through a cast, @ or Move }
               t := tvoid
            else begin
               expect(scolon, 14);
               if (sy = spacked) or (sy = sarray) then begin
                  pk := sy = spacked;
                  if pk then getsym;
                  expect(sarray, 67);
                  if turbo and (sy = sof) then t := openarray
                  else t := schema(pk, true)
               end else
                  t := typeden
            end;
            if iscon and not isscalar(t) then isvar := true;
            if not isvar and hasfile(t) then error(84);
            for i := first to lasts do begin
               syms[i].typ := t;
               syms[i].isvarpar := isvar;
               syms[i].isconstpar := iscon;
               syms[i].isparam := true;
               if n = plistmax then error(86);
               n := n + 1;
               plist[n].sym := i;
               plist[n].typ := t;
               plist[n].isvar := isvar;
               plist[n].isconst := iscon;
               plist[n].kind := ord(isvar);
               plist[n].sub := 0;
               plist[n].nsub := 0;
               plist[n].subnw := 0;
               plist[n].cfirst := false;
               if typs[t].cf then begin
                  { the address; the first of the specification has each
                    dimension's bounds after it, which the bound
                    identifiers name }
                  syms[i].isvarpar := true;
                  if i = first then begin
                     plist[n].cfirst := true;
                     d := 0;
                     c := t;
                     while typs[c].cf do begin
                        d := d + 1;
                        c := typs[c].base
                     end;
                     plist[n].slot := gparword(nw, 1 + 2 * d, false);
                     d := plist[n].slot + 1;
                     c := t;
                     while typs[c].cf do begin
                        typs[c].bnd := d;
                        d := d + 2;
                        c := typs[c].base
                     end
                  end else
                     plist[n].slot := gparword(nw, 1, false)
               end else if not isvar and (t = treal) then
                  plist[n].slot := gparword(nw, 2, true)
               else
                  plist[n].slot := gparword(nw, 1, false);
               if parpooltop + syms[i].len > poolmax then error(51);
               plist[n].name := parpooltop + 1;
               plist[n].len := syms[i].len;
               for k := 0 to syms[i].len - 1 do
                  parpool[parpooltop + 1 + k] := pool[syms[i].name + k];
               parpooltop := parpooltop + syms[i].len
            end
         end;
         done := sy <> ssemicolon;
         if not done then getsym
      until done;
      expect(srparen, 17)
   end;
   { the result's type first: a Turbo string function has a hidden
     last word, the address its result goes to }
   if isfunc then begin
      expect(scolon, 14);
      t := typeden;
      if turbo and istp(t) then nw := nw + 1
      else if not isscalar(t) then error(79);
      syms[s].typ := t
   end;
   { the list goes into pars in one piece, after any procedural
     parameter's own; the words' addresses, now that their number is
     known }
   if partop + n > parmax then error(50);
   syms[s].par := partop + 1;
   syms[s].npar := n;
   syms[s].nw := nw;
   for i := 1 to n do begin
      plist[i].slot := gparadr(plist[i].slot, nw);
      pars[partop + i] := plist[i];
      syms[plist[i].sym].adr := plist[i].slot
   end;
   partop := partop + n;
   for i := 1 to n do
      if plist[i].cfirst then begin
         c := plist[i].typ;
         while typs[c].cf do begin
            typs[c].bnd := gparadr(typs[c].bnd, nw);
            c := typs[c].base
         end;
         enterbounds(plist[i].typ)
      end
end;

{ Routine s, outermost, is known by its name outside this compilation:
  no other such name here may match it in the first extlen characters
  (lower case), all a target's linker may keep. }
procedure extname(s: integer);
var
   i, k, n: integer;
   same: boolean;
begin
   n := syms[s].len;
   if n > extlen then n := extlen;
   for i := scopesym[scopetop - 1] to scopesym[scopetop] - 1 do
      if (i <> s) and (syms[i].ext <> 0) then begin
         same := (syms[i].len = n) or
                 (syms[i].len > extlen) and (n = extlen);
         for k := 0 to n - 1 do
            if same then
               same := pool[syms[i].name + k] = pool[syms[s].name + k];
         if same then error(106)
      end
end;

{ Turbo: the heading of routine s, written again in full at its body,
  must be the one before: the same names, kinds and types.  It is read
  in a scope of its own and dropped }
procedure samehead(s: integer; isfunc: boolean);
var
   par, npar, nw, typ, top, pooltp, i, k, a, b: integer;
   same: boolean;
begin
   par := syms[s].par;
   npar := syms[s].npar;
   nw := syms[s].nw;
   typ := syms[s].typ;
   top := partop;
   pooltp := parpooltop;
   openscope;
   selftyp := syms[s].objt;
   formals(s, isfunc);
   closescope;
   same := congruent(par, npar, syms[s].par, syms[s].npar);
   if isfunc and (syms[s].typ <> typ) then same := false;
   for i := 0 to npar - 1 do
      if same then begin
         a := par + i;
         b := syms[s].par + i;
         if pars[a].len <> pars[b].len then same := false
         else
            for k := 0 to pars[a].len - 1 do
               if parpool[pars[a].name + k] <>
                  parpool[pars[b].name + k] then same := false;
         if pars[a].isconst <> pars[b].isconst then same := false
      end;
   if not same then error(127);
   syms[s].par := par;
   syms[s].npar := npar;
   syms[s].nw := nw;
   syms[s].typ := typ;
   partop := top;
   parpooltop := pooltp
end;

procedure procdecl(isfunc: boolean);
var
   s, i, f: integer;
   body, isasm: boolean;
   kind: symbol;
begin
   kind := sy;
   getsym;
   needident;
   s := lookup;
   body := false;
   if turbo and (s <> 0) then
      if syms[s].cls = ctype then
         if typs[syms[s].typ].isobj then begin
            { Turbo: type.method, a method's body }
            getsym;
            if sy <> speriod then error(13);
            getsym;
            needident;
            f := findfield(syms[s].typ);
            if f = 0 then error(65);
            if (flds[f].meth = 0) or (flds[f].owner <> syms[s].typ) then
               error(65);
            s := flds[f].meth;
            if not syms[s].fwd or ((syms[s].cls = cfunc) <> isfunc) then
               error(10);
            { a constructor's or a destructor's body says so }
            if syms[s].val <> ord(kind = sctor) + 2 * ord(kind = sdtor)
            then error(127);
            body := true
         end;
   if not body and (s >= scopesym[scopetop]) then
      if syms[s].fwd and ((syms[s].cls = cfunc) = isfunc) and
         ((syms[s].cls = cproc) or (syms[s].cls = cfunc)) then
         body := true;
   if not body then begin
      if isfunc then s := enter(cfunc) else s := enter(cproc);
      syms[s].adr := gnewlabel
   end;
   getsym;
   openscope;
   level := level + 1;
   if body and turbo and (sy <> ssemicolon) then samehead(s, isfunc);
   if body then begin
      if (sy = slparen) or (sy = scolon) then error(55);
      for i := 0 to syms[s].npar - 1 do reenter(syms[s].par + i);
      for i := 0 to syms[s].npar - 1 do
         if pars[syms[s].par + i].cfirst then
            enterbounds(pars[syms[s].par + i].typ)
   end else
      formals(s, isfunc);
   { names used in the heading are not used in the block (ISO 6.2.2.7) }
   scopeserial := scopeserial + 1;
   scopeid[scopetop] := scopeserial;
   expect(ssemicolon, 12);
   { TP 6's far and near, about the PC's calls: nothing here.  Turbo's
     assembler routine: its body one asm block }
   isasm := false;
   { the PC's: a routine of machine-code bytes, an interrupt handler }
   if turbo and (isdirective('inline   ') or isdirective('interrupt'))
   then error(123);   { the directive's name is the identifier read }
   while turbo and (isdirective('far      ') or
                    isdirective('near     ') or
                    isdirective('assembler')) do begin
      if isdirective('assembler') then isasm := true;
      getsym;
      expect(ssemicolon, 12)
   end;
   if headonly then begin
      { a unit's interface: its body is in the implementation, or (a
        used unit's) in the unit's own object }
      unitexport(s);
      if ownunit then syms[s].fwd := true else syms[s].ext := 1
   end else if isdirective('forward  ') then begin
      if body then error(10);
      syms[s].fwd := true;
      getsym
   end else if extend and (isdirective('external ') or
                           isdirective('fortran  ')) or
               turbo and isdirective('external ') then begin
      { Turbo has external too: a unit's way to its run-time }
      { a routine compiled elsewhere: no block, no enclosing frame }
      if body then error(10);
      if level <> 1 then error(104);
      if isdirective('external ') then syms[s].ext := 1
      else begin
         syms[s].ext := 2;
         for i := syms[s].par to syms[s].par + syms[s].npar - 1 do
            if (pars[i].kind >= 2) or typs[pars[i].typ].cf then
               error(105)
      end;
      extname(s);
      gextern(s);
      getsym
   end else begin
      syms[s].fwd := false;
      if unitmode and (level = 1) then begin
         syms[s].ext := 3;
         extname(s)
      end;
      { a Turbo unit's interface routine: known outside by its name }
      if syms[s].unit <> 0 then syms[s].ext := 3;
      asmbody := isasm;
      block(s)
   end;
   if not headonly then expect(ssemicolon, 12);
   closescope;
   level := level - 1
end;

{ a block's parts before its statements; nextadr is the frame offset
  below the parameters, dyn the frame word of the stack pointer after
  value conformant arrays, or 0 }
procedure declarations(var nextadr: integer; dyn: integer);
var
   i: integer;
begin
   if turbo then
      { Turbo: the parts in any order, each as often as wanted }
      while sy in [slabel, sconst, stype, svar, sprocedure,
                   sfunction, sctor, sdtor] do
         if sy = slabel then labelpart
         else if sy = sconst then constpart
         else if sy = stype then typepart
         else if sy = svar then varpart(nextadr)
         else procdecl(sy = sfunction);
   if sy = slabel then labelpart;
   if sy = sconst then constpart;
   if sy = stype then typepart;
   if sy = svar then varpart(nextadr);
   framelow[level] := nextadr;
   framedyn[level] := dyn;
   while (sy = sprocedure) or (sy = sfunction) do
      procdecl(sy = sfunction);
   for i := scopesym[scopetop] to symtop do
      if (syms[i].cls = cproc) or (syms[i].cls = cfunc) then
         if syms[i].fwd then error(47)
end;

procedure block;
var
   nextadr, i, k, t, dyn: integer;
   n: item;
   meth, isasm: boolean;
begin
   isasm := asmbody;
   asmbody := false;
   active[level] := fsym;
   { a Turbo method's block is in a with of its Self, its first
     parameter (nested routines' too) }
   meth := false;
   if fsym <> 0 then meth := syms[fsym].objt <> 0;
   if meth then begin
      if withtop = withmax then error(71);
      withtop := withtop + 1;
      withtyp[withtop] := syms[fsym].objt;
      withself[withtop] := scopesym[scopetop]
   end;
   dyn := 0;
   if fsym = 0 then nextadr := 0
   else begin
      nextadr := gframestart(syms[fsym].nw);
      { a structured value parameter is copied into the frame }
      for i := 0 to syms[fsym].npar - 1 do begin
         k := pars[syms[fsym].par + i].sym;
         t := syms[k].typ;
         if syms[k].cls = cvar then
            if not syms[k].isvarpar and not isscalar(t) then begin
               nextadr := nextadr - galign(typs[t].size);
               syms[k].adr := nextadr
            end;
         if syms[k].cls = cvar then
            if typs[t].cf and not pars[syms[fsym].par + i].isvar then
               dyn := 1
      end;
      if dyn <> 0 then begin
         { a value conformant array is copied below the frame, so the
           stack pointer is not a constant distance from the frame }
         nextadr := nextadr - scalarsize;
         dyn := nextadr
      end
   end;
   declarations(nextadr, dyn);
   if fsym = 0 then begin
      { ISO 6.10: each program parameter is a variable of the program }
      for i := 1 to pptop do
         if not ppdecl[i] then begin
            idlen := pplen[i];
            for k := 1 to idlen do
               idbuf[k] := parpool[ppname[i] + k - 1];
            error(126)
         end;
      gmainentry(syms[inputsym].adr, syms[outputsym].adr);
      { Turbo's units are initialised first, in the order they came }
      for i := 1 to unittop do gunitinit(uinit[i]);
      for i := 1 to pptop do
         if pplab[i] <> 0 then gfbind(pplab[i], i)
   end else begin
      gprocentry(fsym, syms[fsym].adr, syms[fsym].nw, nextadr);
      for i := 0 to syms[fsym].npar - 1 do begin
         k := pars[syms[fsym].par + i].sym;
         t := syms[k].typ;
         if syms[k].cls = cvar then
            if not syms[k].isvarpar and istp(t) then
               { a string: as long as it is, not as long as it may
                 be }
               gstrcopyin(pars[syms[fsym].par + i].slot,
                          syms[k].adr, typs[t].hi)
            else if not syms[k].isvarpar and not isscalar(t) then begin
               gcopyin(pars[syms[fsym].par + i].slot, syms[k].adr,
                       typs[t].size);
               { of a descendant, the copy is a t }
               if typs[t].isobj then
                  if typs[t].vmtoff >= 0 then
                     gvmtlocal(syms[k].adr + typs[t].vmtoff, t)
            end
      end;
      for i := 0 to syms[fsym].npar - 1 do begin
         k := pars[syms[fsym].par + i].sym;
         t := syms[k].typ;
         if syms[k].cls = cvar then
            if typs[t].cf and
               not pars[syms[fsym].par + i].isvar then begin
               csize(t, n);
               gconfin(pars[syms[fsym].par + i].slot, n)
            end
      end;
      if dyn <> 0 then gdynbase(dyn);
      for i := scopesym[scopetop] to symtop do
         if (syms[i].cls = cvar) and not syms[i].alias and
            not syms[i].isparam then
            if hasfile(syms[i].typ) then
               glocalfile('p7_finit', syms[i].adr,
                          typs[syms[i].typ].size)
   end;
   if turbo then exitlab[level] := gnewlabel;
   if turbo and (fsym <> 0) then
      if (syms[fsym].val = 1) and (syms[fsym].objt <> 0) then
         gsetresult(1);           { a constructor: built, unless Fail }
   if isasm then begin
      { an assembler routine: a function's result is left in r1 (r1
        and r2 for a real) }
      if sy <> sasm then error(120);
      openseq;
      blockseq[level] := curseq;
      asmblock;
      closeseq
   end else begin
      expect(sbegin, 25);
      openseq;
      blockseq[level] := curseq;
      statement;
      while sy = ssemicolon do begin
         getsym;
         statement
      end;
      closeseq;
      expect(send, 23)
   end;
   { Turbo's exit comes here, its stack as at a statement }
   if turbo then glabelstmt(exitlab[level]);
   for i := scopelab[scopetop] to labtop do
      if not labs[i].defined then
         { Turbo: an unused label is no error, a goto to none is }
         if not turbo or labused(i) then error(40);
   if (fsym <> 0) and not isasm then
      if syms[fsym].cls = cfunc then
         if not syms[fsym].resset and not turbo then error(96);
   if fsym <> 0 then
      for i := scopesym[scopetop] to symtop do
         if (syms[i].cls = cvar) and not syms[i].alias and
            not syms[i].isparam then
            if hasfile(syms[i].typ) then
               glocalfile('p7_fcls ', syms[i].adr,
                          typs[syms[i].typ].size);
   if fsym = 0 then gmainexit
   else if isasm then
      gprocexit(false, false)     { r1 as the asm left it }
   else gprocexit((syms[fsym].cls = cfunc) or turbo and
                  (syms[fsym].val = 1) and (syms[fsym].objt <> 0),
                  syms[fsym].typ = treal);
   if meth then withtop := withtop - 1
end;

{ ------------------------------------------------------ Turbo's units }

{ the unit named by the current identifier, its scope just opened:
  registered (its name, a symbol for unit.name, its initialisation's
  symbol, $init, which no identifier can be), and its index }
function newunit(own: boolean): integer;
var
   u, i, k, n: integer;
   same: boolean;
   nm: packed array [1..5] of char;
begin
   if unittop = unitmax then error(50);
   { the target names a unit's exports from the unit's name: names
     alike in their first unitlen characters would be one }
   for u := 1 to unittop do begin
      n := idlen;
      if n > unitlen then n := unitlen;
      same := (ulen[u] = n) or (ulen[u] > unitlen) and (n = unitlen);
      for k := 1 to n do
         if same then same := parpool[uname[u] + k - 1] = idbuf[k];
      if same then error(106)
   end;
   if parpooltop + idlen > poolmax then error(51);
   nm := 'crt  ';
   if idlen = 3 then
      if (idbuf[1] = nm[1]) and (idbuf[2] = nm[2]) and
         (idbuf[3] = nm[3]) then crtused := true;
   unittop := unittop + 1;
   u := unittop;
   ufirst[u] := 0;
   uname[u] := parpooltop + 1;
   ulen[u] := idlen;
   for k := 1 to idlen do parpool[parpooltop + k] := idbuf[k];
   parpooltop := parpooltop + idlen;
   uexports[u] := 0;
   i := enter(cunit);
   syms[i].val := u;
   ufirst[u] := symtop + 1;
   nm := '$init';
   idlen := 5;
   for k := 1 to 5 do idbuf[k] := nm[k];
   i := enter(cproc);
   syms[i].adr := gnewlabel;
   syms[i].unit := u;
   syms[i].uord := 0;
   if own then syms[i].ext := 3 else syms[i].ext := 1;
   uinit[u] := i;
   newunit := u
end;

{ uses a, b, ...: each a unit whose text came before }
procedure usesclause;
var
   u, k, i: integer;
   found, same, done: boolean;
begin
   getsym;
   repeat
      needident;
      found := false;
      for u := 1 to unittop do
         if ulen[u] = idlen then begin
            same := true;
            for k := 1 to idlen do
               if parpool[uname[u] + k - 1] <> idbuf[k] then
                  same := false;
            if same then begin
               found := true;
               i := u
            end
         end;
      if found then begin
         for k := 1 to vistop do
            if vis[k] = i then error(10);
         if i = curunit then error(10);
         vistop := vistop + 1;
         vis[vistop] := i
      end else begin
         { Turbo's units for the PC itself: BGI graphics, overlays }
         if (idlen = 5) or (idlen = 6) or (idlen = 7) then
            if isdirective('graph    ') or isdirective('graph3   ') or
               isdirective('overlay  ') or isdirective('turbo3   ') then
               error(123);
         error(113)
      end;
      getsym;
      done := sy <> scomma;
      if not done then getsym
   until done;
   expect(ssemicolon, 12)
end;

{ a unit's interface: constants, types, variables, routine headings }
procedure interfacepart(u: integer; own: boolean);
var
   k: integer;
begin
   declunit := u;
   ownunit := own;
   ininterface := true;
   k := 0;
   while sy in [sconst, stype, svar, sprocedure, sfunction] do
      if sy = sconst then constpart
      else if sy = stype then typepart
      else if sy = svar then varpart(k)
      else begin
         headonly := true;
         procdecl(sy = sfunction);
         headonly := false
      end;
   ininterface := false;
   ulast[u] := symtop
end;

{ unit name; interface ...: the heading and interface of a unit, in a
  scope of its own that stays open; its index }
function unithead(own: boolean): integer;
var
   u: integer;
begin
   getsym;
   needident;
   { a unit's own compilation: the target hears so while the unit's
     name is the current identifier, before anything is emitted }
   if own then gunitbegin;
   openscope;
   u := newunit(own);
   getsym;
   expect(ssemicolon, 12);
   expect(sinterface, 114);
   if sy = suses then usesclause;
   interfacepart(u, own);
   unithead := u
end;

{ a unit this one uses: its interface read, its implementation passed
  over to the driver's next mark }
{ ---------------------------------------- Turbo's units found by name }

{ the names a uses clause gives (sy is uses), into lnm[n + 1..] }
procedure usenames(var n: integer);
var
   k: integer;
begin
   repeat
      getsym;
      needident;
      if n = unitmax then error(50);
      n := n + 1;
      lnlen[n] := idlen;
      for k := 1 to idlen do lnm[n][k] := idbuf[k];
      getsym
   until sy <> scomma
end;

{ the names of the units a text uses, its uses clause at hand (after a
  program or unit heading and interface) }
procedure scanuses(var n: integer);
begin
   if sy = sprogram then begin
      while (sy <> ssemicolon) and (sy <> seof) do getsym;
      getsym
   end else if sy = sunitkw then begin
      getsym;
      getsym;
      expect(ssemicolon, 12);
      expect(sinterface, 114)
   end;
   if sy = suses then usenames(n)
end;

{ a unit compiled on its own: its implementation's uses too, past its
  interface }
procedure scanimpluses(var n: integer);
begin
   while (sy <> simpl) and (sy <> seof) do getsym;
   if sy = simpl then begin
      getsym;
      if sy = suses then usenames(n)
   end
end;

{ unit i of lnm, and the units it uses first, in lorder: depth first,
  a unit met again on its own path the error of units that use each
  other }
procedure libvisit(i: integer);
var
   n, first, j, k, m, i2: integer;
   same: boolean;
   deps: array [1..unitmax] of integer;
begin
   if lstate[i] = 1 then begin
      idlen := lnlen[i];
      for k := 1 to idlen do idbuf[k] := lnm[i][k];
      error(125)
   end;
   if lstate[i] = 0 then begin
      lstate[i] := 1;
      if not gunitopen(lnm[i], lnlen[i]) then begin
         idlen := lnlen[i];
         for k := 1 to idlen do idbuf[k] := lnm[i][k];
         error(113)
      end;
      starttext(1);
      nextch;
      getsym;
      if sy <> sunitkw then error(114);
      first := lntop + 1;
      n := lntop;
      scanuses(n);
      { the names it uses, each one entry: a new name new, an old one
        the old }
      for j := first to n do begin
         m := 0;
         for k := 1 to lntop do
            if lnlen[k] = lnlen[j] then begin
               same := true;
               for i2 := 1 to lnlen[j] do
                  if same then same := lnm[k][i2] = lnm[j][i2];
               if same then m := k
            end;
         if m = 0 then begin
            lntop := lntop + 1;
            if lntop <> j then begin
               lnm[lntop] := lnm[j];
               lnlen[lntop] := lnlen[j]
            end;
            lstate[lntop] := 0;
            m := lntop
         end;
         deps[j - first + 1] := m
      end;
      for j := 1 to n - first + 1 do libvisit(deps[j]);
      lstate[i] := 2;
      lotop := lotop + 1;
      lorder[lotop] := i
   end
end;

procedure useunit; forward;

{ $UNITLIB: before the main text, the units it uses (and theirs) found
  in ulib and read, dependencies first, as the driver's stream would
  give them; then the main text from its start }
procedure unitlibrary;
var
   n, i, k: integer;
   own: boolean;
begin
   lntop := 0;
   lotop := 0;
   n := 0;
   own := sy = sunitkw;
   scanuses(n);
   if own then scanimpluses(n);
   lntop := n;
   for i := 1 to n do lstate[i] := 0;
   for i := 1 to n do libvisit(i);
   for i := 1 to lotop do begin
      k := lorder[i];
      if gunitopen(lnm[k], lnlen[k]) then ;
      starttext(1);
      usedtext := true;
      nextch;
      getsym;
      useunit
   end;
   usedtext := false;
   starttext(0);
   reset(src);
   nextch;
   getsym
end;

procedure useunit;
var
   u: integer;
begin
   u := unithead(false);
   if sy <> simpl then error(115);
   unitend := symtop;
   vistop := 0;
   skipunit;
   getsym
end;

{ a unit's own compilation: its interface's variables and routines
  exported, its initialisation a routine of its own }
procedure compileunit;
var
   u, k, isym: integer;
begin
   u := unithead(true);
   curunit := u;
   expect(simpl, 115);
   if sy = suses then usesclause;
   k := 0;
   declarations(k, 0);
   isym := uinit[u];
   if sy = sbegin then begin
      openscope;
      level := 1;
      block(isym);
      closescope;
      level := 0
   end else begin
      expect(send, 23);
      level := 1;
      gprocentry(isym, syms[isym].adr, 0, gframestart(0));
      gprocexit(false, false);
      level := 0
   end;
   if sy <> speriod then error(13);
   gunitend
end;

{ ISO 7185's program heading: its parameters are the program's files }
procedure isoheading;
var
   s, i, k: integer;
   done, seenin, seenout, same: boolean;
begin
   expect(sprogram, 26);
   needident;
   getsym;
   seenin := false;
   seenout := false;
   if sy = slparen then begin
      getsym;
      repeat
         needident;
         s := lookup;
         if s = inputsym then begin
            if seenin then error(95);
            seenin := true
         end else if s = outputsym then begin
            if seenout then error(95);
            seenout := true
         end else begin
            for i := 1 to pptop do
               if pplen[i] = idlen then begin
                  same := true;
                  for k := 1 to idlen do
                     if parpool[ppname[i] + k - 1] <> idbuf[k] then
                        same := false;
                  if same then error(95)
               end;
            if pptop = ppmax then error(50);
            pptop := pptop + 1;
            pplen[pptop] := idlen;
            ppname[pptop] := keepname;
            ppdecl[pptop] := false;
            pplab[pptop] := 0
         end;
         getsym;
         done := sy <> scomma;
         if not done then getsym
      until done;
      expect(srparen, 17)
   end;
   expect(ssemicolon, 12)
end;

{ Turbo Pascal's program heading, which may be left out; its
  parameters, if any, are passed over (input and output are always
  there) }
procedure turboheading;
var
   done: boolean;
begin
   if sy = sprogram then begin
      getsym;
      needident;
      getsym;
      if sy = slparen then begin
         getsym;
         repeat
            needident;
            getsym;
            done := sy <> scomma;
            if not done then getsym
         until done;
         expect(srparen, 17)
      end;
      expect(ssemicolon, 12)
   end;
   if sy = suses then usesclause
end;

procedure programme;
begin
   if turbo then turboheading else isoheading;
   openscope;
   block(0);
   if sy <> speriod then error(13)
end;

{ Pascal/VS: a segment, declarations without a main program, its
  outermost routines known outside by their names }
procedure unitpart;
var
   i, k: integer;
begin
   unitmode := true;
   getsym;
   needident;
   gunitbegin;
   getsym;
   expect(ssemicolon, 12);
   openscope;
   active[level] := 0;
   k := 0;
   declarations(k, 0);
   for i := scopelab[scopetop] to labtop do
      if not labs[i].defined then
         { Turbo: an unused label is no error, a goto to none is }
         if not turbo or labused(i) then error(40);
   if sy <> speriod then error(13);
   gunitend
end;

{ a name for the PC itself, refused by name when used }
procedure pcid(w: pcword);
var
   k, s: integer;
begin
   idlen := 0;
   for k := 1 to 11 do
      if w[k] <> ' ' then begin
         idlen := idlen + 1;
         idbuf[idlen] := w[k]
      end;
   s := enter(cpc)
end;

procedure inituniverse;
var
   s, i: integer;
   nm: packed array [1..10] of char;
begin
   for i := 1 to strmax do strtypes[i] := 0;
   for i := 1 to typmax do settypes[i] := 0;
   openscope;
   tint := newtype(fint, scalarsize);
   tbool := newtype(fbool, scalarsize);
   typs[tbool].hi := 1;
   tchar := newtype(fchar, scalarsize);
   typs[tchar].hi := 255;
   tnil := newtype(fpointer, scalarsize);
   tempty := newtype(fset, setsize);
   treal := newtype(freal, realsize);
   s := stdid('integer  ', ctype);
   syms[s].typ := tint;
   s := stdid('boolean  ', ctype);
   syms[s].typ := tbool;
   s := stdid('char     ', ctype);
   syms[s].typ := tchar;
   s := stdid('real     ', ctype);
   syms[s].typ := treal;
   { BP 7's PChar, ^Char with its extended syntax }
   { BP 7's OpenString ($P+): a string parameter of any declared
     length; a var one takes any string variable, as $V- lets all }
   nm := 'openstring';
   idlen := 10;
   for i := 1 to 10 do idbuf[i] := nm[i];
   s := enter(ctype);
   topenstr := newtype(fstr, 256);
   typs[topenstr].base := tchar;
   typs[topenstr].lo := 0;
   typs[topenstr].hi := 255;
   syms[s].typ := topenstr;
   s := stdid('pchar    ', ctype);
   tpchar := newtype(fpointer, scalarsize);
   typs[tpchar].base := tchar;
   syms[s].typ := tpchar;
   { Turbo's 8087 types ($N+): p7's real under other names }
   s := stdid('single   ', ctype);
   syms[s].typ := treal;
   s := stdid('double   ', ctype);
   syms[s].typ := treal;
   s := stdid('extended ', ctype);
   syms[s].typ := treal;
   s := stdid('comp     ', ctype);
   syms[s].typ := treal;
   ttext := newtype(ffile, filehdr + galign(1));
   typs[ttext].base := tchar;
   typs[ttext].lo := 1;
   s := stdid('text     ', ctype);
   syms[s].typ := ttext;
   inputsym := stdid('input    ', cvar);
   syms[inputsym].typ := ttext;
   syms[inputsym].adr := gstdfile(galign(typs[ttext].size));
   outputsym := stdid('output   ', cvar);
   syms[outputsym].typ := ttext;
   syms[outputsym].adr := gstdfile(galign(typs[ttext].size));
   s := stdid('false    ', cconst);
   syms[s].typ := tbool;
   syms[s].val := 0;
   s := stdid('true     ', cconst);
   syms[s].typ := tbool;
   syms[s].val := 1;
   s := stdid('maxint   ', cconst);
   syms[s].typ := tint;
   syms[s].val := maxint;
   s := stdid('write    ', cstdproc);
   syms[s].val := 1;
   s := stdid('writeln  ', cstdproc);
   syms[s].val := 2;
   s := stdid('new      ', cstdproc);
   syms[s].val := 3;
   s := stdid('dispose  ', cstdproc);
   syms[s].val := 4;
   s := stdid('abs      ', cstdfunc);
   syms[s].val := 1;
   s := stdid('sqr      ', cstdfunc);
   syms[s].val := 2;
   s := stdid('odd      ', cstdfunc);
   syms[s].val := 3;
   s := stdid('ord      ', cstdfunc);
   syms[s].val := 4;
   s := stdid('chr      ', cstdfunc);
   syms[s].val := 5;
   s := stdid('succ     ', cstdfunc);
   syms[s].val := 6;
   s := stdid('pred     ', cstdfunc);
   syms[s].val := 7;
   s := stdid('trunc    ', cstdfunc);
   syms[s].val := 8;
   s := stdid('round    ', cstdfunc);
   syms[s].val := 9;
   s := stdid('sin      ', cstdfunc);
   syms[s].val := 10;
   s := stdid('cos      ', cstdfunc);
   syms[s].val := 11;
   s := stdid('exp      ', cstdfunc);
   syms[s].val := 12;
   s := stdid('ln       ', cstdfunc);
   syms[s].val := 13;
   s := stdid('sqrt     ', cstdfunc);
   syms[s].val := 14;
   s := stdid('arctan   ', cstdfunc);
   syms[s].val := 15;
   s := stdid('eof      ', cstdfunc);
   syms[s].val := 16;
   s := stdid('eoln     ', cstdfunc);
   syms[s].val := 17;
   s := stdid('read     ', cstdproc);
   syms[s].val := 5;
   s := stdid('readln   ', cstdproc);
   syms[s].val := 6;
   s := stdid('reset    ', cstdproc);
   syms[s].val := 7;
   s := stdid('rewrite  ', cstdproc);
   syms[s].val := 8;
   s := stdid('get      ', cstdproc);
   syms[s].val := 9;
   s := stdid('put      ', cstdproc);
   syms[s].val := 10;
   s := stdid('page     ', cstdproc);
   syms[s].val := 11;
   s := stdid('pack     ', cstdproc);
   syms[s].val := 12;
   s := stdid('unpack   ', cstdproc);
   syms[s].val := 13
end;

{ the symbol of required identifier k }
function stdsym(k: kwname): integer;
var
   i: integer;
begin
   idlen := 0;
   for i := 1 to 9 do
      if k[i] <> ' ' then begin
         idlen := idlen + 1;
         idbuf[idlen] := k[i]
      end;
   stdsym := lookup
end;

{ an integer type of Turbo's: lo..hi in size bytes }
function inttype(lo, hi, size: integer): integer;
var
   t: integer;
begin
   t := newtype(fsubr, size);
   typs[t].base := tint;
   typs[t].lo := lo;
   typs[t].hi := hi;
   inttype := t
end;

{ Turbo Pascal's required identifiers, once its mode is known: integer
  is 16 bits and longint 32, char and boolean a byte }
procedure turbouniverse;
var
   s, i, t, a: integer;
   nm: packed array [1..10] of char;
begin
   { -maxint - 1, worked at run time: an ISO constant cannot be it }
   typs[tint].lo := -maxint;
   typs[tint].lo := typs[tint].lo - 1;
   typs[tbool].size := 1;
   typs[tchar].size := 1;
   tshort := inttype(-128, 127, 1);
   tbyte := inttype(0, 255, 1);
   tint16 := inttype(-32768, 32767, 2);
   tword := inttype(0, 65535, 2);
   syms[stdsym('integer  ')].typ := tint16;
   syms[stdsym('maxint   ')].val := 32767;
   s := stdid('shortint ', ctype);
   syms[s].typ := tshort;
   s := stdid('byte     ', ctype);
   syms[s].typ := tbyte;
   s := stdid('word     ', ctype);
   syms[s].typ := tword;
   s := stdid('longint  ', ctype);
   syms[s].typ := tint;
   nm := 'maxlongint';
   idlen := 10;
   for i := 1 to 10 do idbuf[i] := nm[i];
   s := enter(cconst);
   syms[s].typ := tint;
   syms[s].val := maxint;
   s := stdid('inc      ', cstdproc);
   syms[s].val := 14;
   s := stdid('dec      ', cstdproc);
   syms[s].val := 15;
   s := stdid('hi       ', cstdfunc);
   syms[s].val := 18;
   s := stdid('lo       ', cstdfunc);
   syms[s].val := 19;
   s := stdid('swap     ', cstdfunc);
   syms[s].val := 20;
   s := stdid('sizeof   ', cstdfunc);
   syms[s].val := 21;
   s := stdid('halt     ', cstdproc);
   syms[s].val := 16;
   s := stdid('exit     ', cstdproc);
   syms[s].val := 17;
   s := stdid('randomize', cstdproc);
   syms[s].val := 18;
   s := stdid('upcase   ', cstdfunc);
   syms[s].val := 22;
   s := stdid('random   ', cstdfunc);
   syms[s].val := 23;
   s := stdid('frac     ', cstdfunc);
   syms[s].val := 24;
   s := stdid('int      ', cstdfunc);
   syms[s].val := 25;
   s := stdid('pi       ', cstdfunc);
   syms[s].val := 26;
   s := stdid('length   ', cstdfunc);
   syms[s].val := 27;
   s := stdid('copy     ', cstdfunc);
   syms[s].val := 28;
   s := stdid('pos      ', cstdfunc);
   syms[s].val := 29;
   s := stdid('concat   ', cstdfunc);
   syms[s].val := 30;
   s := stdid('insert   ', cstdproc);
   syms[s].val := 19;
   s := stdid('delete   ', cstdproc);
   syms[s].val := 20;
   s := stdid('str      ', cstdproc);
   syms[s].val := 21;
   s := stdid('val      ', cstdproc);
   syms[s].val := 22;
   s := stdid('assign   ', cstdproc);
   syms[s].val := 23;
   s := stdid('close    ', cstdproc);
   syms[s].val := 24;
   s := stdid('append   ', cstdproc);
   syms[s].val := 25;
   s := stdid('erase    ', cstdproc);
   syms[s].val := 26;
   s := stdid('rename   ', cstdproc);
   syms[s].val := 27;
   s := stdid('flush    ', cstdproc);
   syms[s].val := 28;
   s := stdid('seek     ', cstdproc);
   syms[s].val := 29;
   s := stdid('blockread', cstdproc);
   syms[s].val := 30;
   nm := 'blockwrite';
   idlen := 10;
   for i := 1 to 10 do idbuf[i] := nm[i];
   s := enter(cstdproc);
   syms[s].val := 31;
   s := stdid('truncate ', cstdproc);
   syms[s].val := 32;
   nm := 'paramcount';
   idlen := 10;
   for i := 1 to 10 do idbuf[i] := nm[i];
   s := enter(cstdfunc);
   syms[s].val := 34;
   s := stdid('paramstr ', cstdfunc);
   syms[s].val := 35;
   tptr := newtype(fpointer, scalarsize);
   s := stdid('pointer  ', ctype);
   syms[s].typ := tptr;
   tvoid := newtype(frecord, 0);
   s := stdid('getmem   ', cstdproc);
   syms[s].val := 33;
   s := stdid('freemem  ', cstdproc);
   syms[s].val := 34;
   s := stdid('mark     ', cstdproc);
   syms[s].val := 35;
   s := stdid('release  ', cstdproc);
   syms[s].val := 36;
   s := stdid('move     ', cstdproc);
   syms[s].val := 37;
   s := stdid('fillchar ', cstdproc);
   syms[s].val := 38;
   { the PC's own, which p7 does not carry (docs/plans/swag.md, S2):
     a use is refused by name; a program's own declaration hides one }
   pcid('mem        ');
   pcid('memw       ');
   pcid('meml       ');
   pcid('port       ');
   pcid('portw      ');
   pcid('seg        ');
   pcid('ofs        ');
   pcid('dseg       ');
   pcid('cseg       ');
   pcid('sseg       ');
   pcid('sptr       ');
   pcid('ptr        ');
   pcid('intr       ');
   pcid('msdos      ');
   pcid('getintvec  ');
   pcid('setintvec  ');
   pcid('keep       ');
   pcid('swapvectors');
   pcid('exec       ');
   pcid('registers  ');
   pcid('prefixseg  ');
   pcid('inline     ');
   pcid('test8087   ');
   s := stdid('break    ', cstdproc);
   syms[s].val := 39;
   s := stdid('continue ', cstdproc);
   syms[s].val := 40;
   s := stdid('include  ', cstdproc);
   syms[s].val := 41;
   s := stdid('exclude  ', cstdproc);
   syms[s].val := 42;
   s := stdid('high     ', cstdfunc);
   syms[s].val := 40;
   s := stdid('low      ', cstdfunc);
   syms[s].val := 41;
   s := stdid('typeof   ', cstdfunc);
   syms[s].val := 39;
   s := stdid('addr     ', cstdfunc);
   syms[s].val := 36;
   s := stdid('memavail ', cstdfunc);
   syms[s].val := 37;
   s := stdid('maxavail ', cstdfunc);
   syms[s].val := 38;
   s := stdid('ioresult ', cstdfunc);
   syms[s].val := 31;
   s := stdid('seekeof  ', cstdfunc);
   syms[s].val := 50;
   s := stdid('seekeoln ', cstdfunc);
   syms[s].val := 51;
   s := stdid('filepos  ', cstdfunc);
   syms[s].val := 32;
   s := stdid('filesize ', cstdfunc);
   syms[s].val := 33;
   randsym := stdid('randseed ', cvar);
   syms[randsym].typ := tint;
   syms[randsym].adr := gstdvar(scalarsize);
   { the System variables the run-time keeps }
   s := stdid('filemode ', cvar);
   syms[s].typ := tbyte;
   syms[s].adr := gcvar(1);
   s := stdid('exitproc ', cvar);
   syms[s].typ := tptr;
   syms[s].adr := gcvar(2);
   s := stdid('exitcode ', cvar);
   syms[s].typ := tint16;
   syms[s].adr := gcvar(3);
   s := stdid('erroraddr', cvar);
   syms[s].typ := tptr;
   syms[s].adr := gcvar(4);
   s := stdid('inoutres ', cvar);
   syms[s].typ := tint16;
   syms[s].adr := gcvar(5);
   s := stdid('heaperror', cvar);
   syms[s].typ := tptr;
   syms[s].adr := gcvar(6);
   s := stdid('chdir    ', cstdproc);
   syms[s].val := 43;
   s := stdid('mkdir    ', cstdproc);
   syms[s].val := 44;
   s := stdid('rmdir    ', cstdproc);
   syms[s].val := 45;
   s := stdid('getdir   ', cstdproc);
   syms[s].val := 46;
   nm := 'settextbuf';
   idlen := 10;
   for i := 1 to 10 do idbuf[i] := nm[i];
   s := enter(cstdproc);
   syms[s].val := 47;
   s := stdid('fail     ', cstdproc);
   syms[s].val := 48;
   s := stdid('runerror ', cstdproc);
   syms[s].val := 49
end;

begin { compiler }
   initscanner;
   ginit;
   inituniverse;
   nextch;
   getsym;
   begun := true;
   if turbo then turbouniverse;
   stdtop := symtop;
   unitend := stdtop;
   { $UNITLIB: the units it uses found by name, read first }
   if turbo and unitlib then unitlibrary;
   { the texts of the units this one uses, the driver's, first }
   while usedtext and (sy = sunitkw) do useunit;
   if turbo and (sy = sunitkw) then compileunit
   else if extend and isdirective('segment  ') then unitpart
   else programme;
99:
   gfinish(errors);
   { a failed compile leaves no assembler, and ends with the return
     code 8 (IBM's for errors), so a make, a script or a job step can
     tell.  The file is emptied rather than left half written: FPC's
     halt does not write out what obj still holds }
   (*$E+*)
   if errors > 0 then begin
      rewrite(obj);
      halt(8)
   end
end;

begin { p7 }
   reset(src);
   rewrite(obj);
   compiler
end.
