
{ ---------------------------------------------------------------- parser }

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
   same := sy = sident;
   for i := 1 to 9 do
      if same then
         if i <= idlen then same := idbuf[i] = k[i]
         else same := k[i] = ' ';
   isdirective := same and (idlen <= 9)
end;

procedure mkconst(var x: item; t, v: integer);
begin
   x.mode := mconst;
   x.typ := t;
   x.val := v;
   x.lev := 0;
   x.adr := 0;
   x.r := 0
end;

{ the current identifier, which must be declared }
function declared: integer;
var
   s: integer;
begin
   needident;
   s := lookup;
   if s = 0 then error(11);
   declared := s
end;

{ a constant: [sign] (unsigned number or constant identifier), or a
  character string of length one }
procedure constant(var t, v: integer);
var
   signed, neg: boolean;
   s: integer;
begin
   signed := (sy = splus) or (sy = sminus);
   neg := sy = sminus;
   if signed then getsym;
   if sy = snumber then begin
      t := tint;
      v := ival;
      getsym
   end else if sy = sident then begin
      s := declared;
      if syms[s].cls <> cconst then error(28);
      t := syms[s].typ;
      v := syms[s].val;
      getsym
   end else if (sy = sstring) and not signed then begin
      if strlen <> 1 then error(32);
      t := tchar;
      v := ord(strbuf[1]);
      getsym
   end else
      error(28);
   if signed then begin
      if t <> tint then error(30);
      if neg then v := -v
   end
end;

{ a type denoter; only type identifiers so far }
function typeden: integer;
var
   s: integer;
begin
   if sy <> sident then error(32);
   s := declared;
   if syms[s].cls <> ctype then error(27);
   getsym;
   typeden := syms[s].typ
end;

{ ------------------------------------------------------------ expressions }

procedure expression(var x: item); forward;

{ the variable symbol s names (its identifier already read) }
procedure designator(s: integer; var x: item);
begin
   x.typ := syms[s].typ;
   x.r := 0;
   x.val := 0;
   if syms[s].lev = 0 then begin
      x.mode := mglob;
      x.lev := 0;
      x.adr := syms[s].adr
   end else begin
      x.mode := mlocal;
      x.lev := syms[s].lev;
      x.adr := syms[s].adr
   end;
   if syms[s].isvarpar then gderef(x)
end;

{ x := x op y, folded when both are constants }
procedure fold(op: symbol; var x: item; var y: item);
var
   a, b, r: integer;
begin
   a := x.val;
   b := y.val;
   r := 0;
   if op = splus then begin
      if ((b > 0) and (a > maxint - b)) or ((b < 0) and (a < -maxint - b)) then
         error(45);
      r := a + b
   end else if op = sminus then begin
      if ((b < 0) and (a > maxint + b)) or ((b > 0) and (a < -maxint + b)) then
         error(45);
      r := a - b
   end else if op = sstar then begin
      if (a <> 0) and (b <> 0) then
         if abs(b) > maxint div abs(a) then error(45);
      r := a * b
   end else if op = sdiv then begin
      if b = 0 then error(44);
      r := a div b
   end else if op = smod then begin
      if b <= 0 then error(44);
      r := a - (a div b) * b;
      if r < 0 then r := r + b
   end else if op = sand then r := ord((a = 1) and (b = 1))
   else if op = sor then r := ord((a = 1) or (b = 1))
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
   rel: boolean;
begin
   rel := op in [seql, sneq, slss, sleq, sgtr, sgeq];
   if op in [splus, sminus, sstar, sdiv, smod] then begin
      if (x.typ <> tint) or (y.typ <> tint) then error(30)
   end else if op = sslash then
      error(32)
   else if op in [sand, sor] then begin
      if (x.typ <> tbool) or (y.typ <> tbool) then error(31)
   end else if x.typ <> y.typ then
      error(29);
   if (x.mode = mconst) and (y.mode = mconst) then fold(op, x, y)
   else gop(op, x, y);
   if rel then x.typ := tbool
end;

{ a call of the procedure or function s, its identifier already read }
procedure call(s: integer; var x: item);
var
   save, n, p, v: integer;
   a: item;
   done: boolean;
begin
   gspill(save);
   n := 0;
   if sy = slparen then begin
      getsym;
      repeat
         if n >= syms[s].npar then error(35);
         p := syms[s].par + n;
         if pars[p].isvar then begin
            v := declared;
            if syms[v].cls <> cvar then error(36);
            getsym;
            designator(v, a);
            if a.typ <> pars[p].typ then error(29);
            gaddr(a)
         end else begin
            expression(a);
            if a.typ <> pars[p].typ then error(29);
            gload(a)
         end;
         n := n + 1;
         done := sy <> scomma;
         if not done then getsym
      until done;
      if sy <> srparen then error(56);
      getsym
   end;
   if n <> syms[s].npar then error(35);
   gcall(syms[s].adr, syms[s].lev + 1, n, save);
   if syms[s].cls = cfunc then begin
      gresult(x);
      x.typ := syms[s].typ
   end
end;

procedure stdfunc(code: integer; var x: item);
begin
   expect(slparen, 16);
   expression(x);
   if code = 1 then begin          { abs }
      if x.typ <> tint then error(30);
      if x.mode = mconst then x.val := abs(x.val) else gabs(x)
   end else if code = 2 then begin { sqr }
      if x.typ <> tint then error(30);
      if x.mode = mconst then begin
         if x.val <> 0 then
            if abs(x.val) > maxint div abs(x.val) then error(45);
         x.val := x.val * x.val
      end else
         gsqr(x)
   end else if code = 3 then begin { odd }
      if x.typ <> tint then error(30);
      if x.mode = mconst then x.val := ord(odd(x.val)) else godd(x);
      x.typ := tbool
   end else if code = 4 then       { ord }
      x.typ := tint
   else if code = 5 then begin     { chr }
      if x.typ <> tint then error(30);
      if x.mode = mconst then
         if (x.val < 0) or (x.val > 255) then error(53);
      x.typ := tchar
   end else if (code = 6) or (code = 7) then begin  { succ, pred }
      if x.mode = mconst then begin
         if code = 6 then begin
            if x.val = maxint then error(45);
            x.val := x.val + 1
         end else begin
            if x.val = -maxint then error(45);
            x.val := x.val - 1
         end
      end else if code = 6 then gaddconst(x, 1)
      else gaddconst(x, -1)
   end;
   expect(srparen, 17)
end;

procedure factor(var x: item);
var
   s: integer;
begin
   if sy = snumber then begin
      mkconst(x, tint, ival);
      getsym
   end else if sy = sstring then begin
      if strlen <> 1 then error(32);
      mkconst(x, tchar, ord(strbuf[1]));
      getsym
   end else if sy = slparen then begin
      getsym;
      expression(x);
      expect(srparen, 17)
   end else if sy = snot then begin
      getsym;
      factor(x);
      if x.typ <> tbool then error(31);
      if x.mode = mconst then x.val := 1 - x.val else gnot(x)
   end else if sy = sident then begin
      s := declared;
      getsym;
      if syms[s].cls = cconst then mkconst(x, syms[s].typ, syms[s].val)
      else if syms[s].cls = cvar then designator(s, x)
      else if syms[s].cls = cfunc then call(s, x)
      else if syms[s].cls = cstdfunc then stdfunc(syms[s].val, x)
      else error(33)
   end else
      error(33)
end;

procedure term(var x: item);
var
   op: symbol;
   y: item;
begin
   factor(x);
   while sy in [sstar, sslash, sdiv, smod, sand] do begin
      op := sy;
      getsym;
      if x.mode <> mconst then gload(x);
      factor(y);
      binary(op, x, y)
   end
end;

procedure simpleexpr(var x: item);
var
   op: symbol;
   y: item;
   signed, neg: boolean;
begin
   signed := (sy = splus) or (sy = sminus);
   neg := sy = sminus;
   if signed then getsym;
   term(x);
   if signed then begin
      if x.typ <> tint then error(30);
      if neg then
         if x.mode = mconst then x.val := -x.val else gneg(x)
   end;
   while sy in [splus, sminus, sor] do begin
      op := sy;
      getsym;
      if x.mode <> mconst then gload(x);
      term(y);
      binary(op, x, y)
   end
end;

procedure expression;
var
   op: symbol;
   y: item;
begin
   simpleexpr(x);
   if sy in [seql, sneq, slss, sleq, sgtr, sgeq] then begin
      op := sy;
      getsym;
      if x.mode <> mconst then gload(x);
      simpleexpr(y);
      binary(op, x, y)
   end
end;

{ ------------------------------------------------------------- statements }

{ write and writeln to output }
procedure stdproc(code: integer);
var
   x, w, n: item;
   done: boolean;
begin
   if sy = slparen then begin
      getsym;
      repeat
         if (sy = sstring) and (strlen <> 1) then begin
            mkconst(n, tint, strlen);
            gstring(x);
            getsym;
            gload(n);
            if sy = scolon then begin
               getsym;
               expression(w);
               if w.typ <> tint then error(30)
            end else
               mkconst(w, tint, n.val);
            gload(w);
            gcallrtn('p7_wrs  ', 3)
         end else begin
            expression(x);
            gload(x);
            if sy = scolon then begin
               getsym;
               expression(w);
               if w.typ <> tint then error(30)
            end else if x.typ = tint then
               mkconst(w, tint, 11)
            else if x.typ = tbool then
               mkconst(w, tint, 5)
            else
               mkconst(w, tint, 1);
            gload(w);
            if x.typ = tint then gcallrtn('p7_wri  ', 2)
            else if x.typ = tbool then gcallrtn('p7_wrb  ', 2)
            else gcallrtn('p7_wrc  ', 2)
         end;
         done := sy <> scomma;
         if not done then getsym
      until done;
      expect(srparen, 17)
   end;
   if code = 2 then gcallrt('p7_wln  ')
end;

procedure statement;
var
   s, l, ltop, lend, lhit, lnext, labpc, first, t, v, i: integer;
   x, y, a, b: item;
   up, done, more: boolean;
begin
   if sy = snumber then begin
      if ival > 9999 then error(41);
      l := findlab(ival);
      if l = 0 then error(38);
      if labs[l].defined then error(39);
      labs[l].defined := true;
      glabel(labs[l].alab);
      getsym;
      expect(scolon, 14)
   end;
   if sy = sident then begin
      s := declared;
      getsym;
      if syms[s].cls = cvar then begin
         designator(s, x);
         expect(sbecomes, 15);
         expression(y);
         if x.typ <> y.typ then error(29);
         gstore(x, y)
      end else if syms[s].cls = cfunc then begin
         { the result of a function whose body this is in }
         if syms[s].lev + 1 > level then error(54);
         if active[syms[s].lev + 1] <> s then error(54);
         x.mode := mlocal;
         x.lev := syms[s].lev + 1;
         x.adr := offres;
         x.typ := syms[s].typ;
         x.r := 0;
         expect(sbecomes, 15);
         expression(y);
         if x.typ <> y.typ then error(29);
         gstore(x, y)
      end else if syms[s].cls = cproc then
         call(s, x)
      else if syms[s].cls = cstdproc then
         stdproc(syms[s].val)
      else
         error(60)
   end else if sy = sbegin then begin
      getsym;
      statement;
      while sy = ssemicolon do begin
         getsym;
         statement
      end;
      expect(send, 23)
   end else if sy = sif then begin
      getsym;
      expression(x);
      if x.typ <> tbool then error(31);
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
      expression(x);
      if x.typ <> tbool then error(31);
      expect(sdo, 20);
      gfjump(x, lend);
      statement;
      gjump(ltop);
      glabel(lend)
   end else if sy = srepeat then begin
      getsym;
      ltop := gnewlabel;
      glabel(ltop);
      labpc := gpc;
      statement;
      while sy = ssemicolon do begin
         getsym;
         statement
      end;
      expect(suntil, 24);
      expression(x);
      if x.typ <> tbool then error(31);
      gbackfjump(x, ltop, labpc)
   end else if sy = sfor then begin
      getsym;
      s := declared;
      if syms[s].cls <> cvar then error(34);
      if (syms[s].lev <> level) or syms[s].isvarpar then error(52);
      getsym;
      designator(s, x);
      expect(sbecomes, 15);
      expression(a);
      if a.typ <> x.typ then error(29);
      gload(a);
      up := sy = sto;
      if not up and (sy <> sdownto) then error(21);
      getsym;
      expression(b);
      if b.typ <> x.typ then error(29);
      gload(b);
      expect(sdo, 20);
      lend := gnewlabel;
      ltop := gnewlabel;
      gforbegin(x, a, b, up, lend);
      glabel(ltop);
      statement;
      gforend(x, a, up, ltop, lend)
   end else if sy = scase then begin
      getsym;
      expression(x);
      gload(x);
      expect(sof, 22);
      lend := gnewlabel;
      first := casetop + 1;
      repeat
         lhit := gnewlabel;
         lnext := gnewlabel;
         repeat
            constant(t, v);
            if t <> x.typ then error(29);
            for i := first to casetop do
               if casev[i] = v then error(57);
            if casetop = casemax then error(57);
            casetop := casetop + 1;
            casev[casetop] := v;
            gcasetest(x.r, v, lhit);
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
         end
      until not more;
      gcaseerror;
      glabel(lend);
      expect(send, 23);
      freereg(x.r);
      casetop := first - 1
   end else if sy = sgoto then begin
      getsym;
      if sy <> snumber then error(41);
      l := findlab(ival);
      if l = 0 then error(38);
      gjump(labs[l].alab);
      getsym
   end else if sy = swith then
      error(32)
end;

{ ----------------------------------------------------------- declarations }

procedure labelpart;
var
   done: boolean;
begin
   getsym;
   repeat
      if sy <> snumber then error(41);
      if ival > 9999 then error(41);
      if findlab(ival) <> 0 then error(39);
      if labtop = labmax then error(42);
      labtop := labtop + 1;
      labs[labtop].num := ival;
      labs[labtop].alab := gnewlabel;
      labs[labtop].defined := false;
      getsym;
      done := sy <> scomma;
      if not done then getsym
   until done;
   expect(ssemicolon, 12)
end;

procedure constpart;
var
   s, t, v: integer;
begin
   getsym;
   repeat
      needident;
      s := enter(cconst);
      getsym;
      expect(seql, 18);
      constant(t, v);
      syms[s].typ := t;
      syms[s].val := v;
      expect(ssemicolon, 12)
   until sy <> sident
end;

procedure typepart;
var
   s: integer;
begin
   getsym;
   repeat
      needident;
      s := enter(ctype);
      getsym;
      expect(seql, 18);
      syms[s].typ := typeden;
      expect(ssemicolon, 12)
   until sy <> sident
end;

procedure varpart(var nextadr: integer);
var
   s, first, t: integer;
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
      t := typeden;
      for s := first to symtop do begin
         syms[s].typ := t;
         if level = 0 then
            syms[s].adr := gglobal(typs[t].size)
         else begin
            nextadr := nextadr - typs[t].size;
            syms[s].adr := nextadr
         end
      end;
      expect(ssemicolon, 12)
   until sy <> sident
end;

procedure block(fsym: integer); forward;

{ a parameter of procedure s, into the symbol table again from pars }
procedure reenter(p, i: integer);
var
   k, n: integer;
begin
   idlen := pars[p].len;
   for k := 1 to idlen do idbuf[k] := parpool[pars[p].name + k - 1];
   n := enter(cvar);
   syms[n].typ := pars[p].typ;
   syms[n].isvarpar := pars[p].isvar;
   syms[n].adr := gparadr(i)
end;

procedure procdecl(isfunc: boolean);
var
   s, i, k, n, t, first: integer;
   isvar, done, body: boolean;
begin
   getsym;
   needident;
   s := lookup;
   body := false;
   if s >= scopesym[scopetop] then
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
   if body then begin
      if (sy = slparen) or (sy = scolon) then error(55);
      for i := 0 to syms[s].npar - 1 do reenter(syms[s].par + i, i)
   end else begin
      syms[s].par := partop + 1;
      n := 0;
      if sy = slparen then begin
         getsym;
         repeat
            isvar := sy = svar;
            if isvar then getsym;
            if (sy = sprocedure) or (sy = sfunction) then error(32);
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
            expect(scolon, 14);
            t := typeden;
            for i := first to symtop do begin
               syms[i].typ := t;
               syms[i].isvarpar := isvar;
               syms[i].adr := gparadr(n);
               if partop = parmax then error(50);
               if parpooltop + syms[i].len > poolmax then error(51);
               partop := partop + 1;
               pars[partop].typ := t;
               pars[partop].isvar := isvar;
               pars[partop].name := parpooltop + 1;
               pars[partop].len := syms[i].len;
               for k := 0 to syms[i].len - 1 do
                  parpool[parpooltop + 1 + k] := pool[syms[i].name + k];
               parpooltop := parpooltop + syms[i].len;
               n := n + 1
            end;
            done := sy <> ssemicolon;
            if not done then getsym
         until done;
         expect(srparen, 17)
      end;
      syms[s].npar := n;
      if isfunc then begin
         expect(scolon, 14);
         syms[s].typ := typeden
      end
   end;
   expect(ssemicolon, 12);
   if isdirective('forward  ') then begin
      if body then error(10);
      syms[s].fwd := true;
      getsym
   end else begin
      syms[s].fwd := false;
      block(s)
   end;
   expect(ssemicolon, 12);
   closescope;
   level := level - 1
end;

procedure block;
var
   nextadr, i: integer;
begin
   if fsym = 0 then nextadr := 0
   else nextadr := gframestart(syms[fsym].npar);
   if sy = slabel then labelpart;
   if sy = sconst then constpart;
   if sy = stype then typepart;
   if sy = svar then varpart(nextadr);
   while (sy = sprocedure) or (sy = sfunction) do procdecl(sy = sfunction);
   for i := scopesym[scopetop] to symtop do
      if (syms[i].cls = cproc) or (syms[i].cls = cfunc) then
         if syms[i].fwd then error(47);
   active[level] := fsym;
   if fsym = 0 then gmainentry
   else gprocentry(fsym, syms[fsym].adr, syms[fsym].npar, nextadr);
   expect(sbegin, 25);
   statement;
   while sy = ssemicolon do begin
      getsym;
      statement
   end;
   expect(send, 23);
   for i := scopelab[scopetop] to labtop do
      if not labs[i].defined then error(40);
   if fsym = 0 then gmainexit
   else gprocexit(syms[fsym].cls = cfunc)
end;

procedure programme;
var
   done: boolean;
begin
   expect(sprogram, 26);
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
   expect(ssemicolon, 12);
   openscope;
   block(0);
   if sy <> speriod then error(13)
end;

procedure inituniverse;
var
   s: integer;
begin
   openscope;
   tint := newtype(fint, 4);
   tbool := newtype(fbool, 4);
   tchar := newtype(fchar, 4);
   s := stdid('integer  ', ctype);
   syms[s].typ := tint;
   s := stdid('boolean  ', ctype);
   syms[s].typ := tbool;
   s := stdid('char     ', ctype);
   syms[s].typ := tchar;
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
   syms[s].val := 7
end;

begin { compiler }
   initscanner;
   inituniverse;
   ginit;
   nextch;
   getsym;
   programme;
99:
   writeln(obj, '# p7: ', errors:1, ' errors')
end;

begin { p7 }
   reset(src);
   rewrite(obj);
   compiler
end.
