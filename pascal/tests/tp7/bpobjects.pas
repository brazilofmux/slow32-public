{$F+}
program bpobjects;
{ TP 6's Objects unit: collections (ForEach and FirstThat with local
  procedures, AtFree, AtDelete), a sorted string collection, a stream
  storing a collection of registered objects (Ofs(TypeOf(T)^), @T.Load)
  and loading it back, an open that fails, TRect }
uses objects;
type
  pnum = ^tnum;
  tnum = object(tobject)
    v: integer;
    constructor init(n: integer);
    constructor load(var s: tstream);
    procedure store(var s: tstream);
  end;
const rnum: tstreamrec = (objtype: 1000; vmtlink: ofs(typeof(tnum)^);
                          load: @tnum.load; store: @tnum.store);
constructor tnum.init(n: integer);
begin
  tobject.init;
  v := n
end;
constructor tnum.load(var s: tstream);
begin
  tobject.init;
  s.read(v, sizeof(v))
end;
procedure tnum.store(var s: tstream);
begin
  s.write(v, sizeof(v))
end;
var c: tcollection; sc: tstringcollection; st: tdosstream;
    p: pnum; i: integer; total: integer; r: trect; pt: tpoint;
    back: tcollection;
    { Search's index: TP's integer, FPC's longint }
    j: {$IFDEF FPC} longint {$ELSE} integer {$ENDIF};
procedure sumall;
  procedure add(item: pointer);
  begin
    total := total + pnum(item)^.v
  end;
begin
  total := 0;
  c.foreach(@add)
end;
function firstbig(limit: integer): pnum;
  function big(item: pointer): boolean;
  begin
    big := pnum(item)^.v > limit
  end;
begin
  firstbig := c.firstthat(@big)
end;
procedure showall;
  { ForEach's action is a local procedure, as TP's manual has it }
  procedure shows(item: pointer);
  begin
    write(pstring(item)^, ' ')
  end;
begin
  sc.foreach(@shows)
end;
begin
  registertype(rnum);
  c.init(4, 4);
  for i := 1 to 10 do c.insert(new(pnum, init(i * i)));
  writeln(c.count, ' ', c.limit, ' ', pnum(c.at(3))^.v);
  sumall; writeln(total);
  writeln(firstbig(40)^.v, ' ', firstbig(1000) = nil);
  c.atfree(0); c.atdelete(0); writeln(c.count, ' ', pnum(c.at(0))^.v);
  sc.init(5, 5);
  sc.insert(newstr('pear')); sc.insert(newstr('apple'));
  sc.insert(newstr('fig')); sc.insert(newstr('apple'));
  showall; writeln(sc.count);
  if sc.search(newstr('fig'), j) then writeln('fig at ', j);
  sc.done;
  st.init('ob.dat', stcreate);
  c.store(st);
  { (its size is TP's, 16-bit counts; FPC writes 32-bit ones) }
  writeln(st.status, ' ', st.getsize > 0);
  st.done;
  st.init('ob.dat', stopenread);
  back.load(st);
  writeln(st.status, ' ', back.count, ' ', pnum(back.at(0))^.v, ' ',
          pnum(back.at(back.count - 1))^.v);
  st.done;
  st.init('nosuch.dat', stopenread); writeln(st.status); st.done;
  r.assign(1, 1, 10, 5); pt.x := 3; pt.y := 4;
  writeln(r.contains(pt), ' ', r.empty);
  r.grow(-5, 0); writeln(r.empty);
  back.done; c.done
end.
