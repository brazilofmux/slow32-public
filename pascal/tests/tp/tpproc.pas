program tpproc;
{ Turbo's procedural variables: in arrays and records, called inside
  arguments, as parameters, @f := nil and @f = nil; a list made with
  GetMem and casts; Mark/Release; untyped var parameters passed on }
type fn = function(x: integer): integer;
     pr = procedure(var s: string; n: integer);
     node = record v: integer; next: pointer end;
     pnode = ^node;
     handler = record name: string[8]; f: fn end;
var table: array [1..3] of fn; h: array [1..2] of handler; g: fn;
    p: pr; s: string; i: integer; head, q, mk: pointer; n: pnode;
    total: longint;
{$F+}
function dbl(x: integer): integer; begin dbl := 2 * x end;
function sq(x: integer): integer; begin sq := x * x end;
function neg(x: integer): integer; begin neg := -x end;
procedure rep(var s: string; n: integer);
var k: integer; begin s := ''; for k := 1 to n do s := s + '*' end;
{$F-}
function compose(a, b: fn; x: integer): integer;
begin compose := a(b(x)) end;
procedure swapwords(var a, b; n: integer);
var t: array [1..16] of byte;
begin move(a, t, n); move(b, a, n); move(t, b, n) end;
procedure passon(var x; n: integer); begin fillchar(x, n, 0) end;
begin
  table[1] := dbl; table[2] := sq; table[3] := neg;
  for i := 1 to 3 do write(table[i](i + 4), ' '); writeln;
  writeln(compose(dbl, sq, 3), ' ', compose(table[3], table[1], 5));
  writeln(dbl(table[2](3)), ' ', table[1](table[2](2)));
  h[1].name := 'double'; h[1].f := dbl; h[2].name := 'square';
      h[2].f := sq;
  for i := 1 to 2 do writeln(h[i].name, ' ', h[i].f(7));
  @g := nil; writeln(@g = nil); g := neg; writeln(@g = nil, ' ', g(9));
  p := rep; p(s, 5); writeln(s);
  head := nil;
  for i := 1 to 4 do begin
    getmem(q, sizeof(node)); pnode(q)^.v := i * 10;
      pnode(q)^.next := head; head := q
  end;
  total := 0; q := head;
  while q <> nil do begin n := q; total := total + n^.v;
      q := n^.next end;
  writeln(total);
  mark(mk); for i := 1 to 100 do new(n); release(mk); writeln('marked');
  i := 1234; total := 5678; swapwords(i, total, 2); writeln(i, ' ',
      total);
  passon(i, sizeof(i)); writeln(i)
end.
