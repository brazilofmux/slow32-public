program tpptr;
{ Turbo's casts (values cut and extended, variables seen as another
  type of their size), absolute, pointer and @, GetMem/FreeMem,
  untyped var parameters with FillChar and Move, procedural variables,
  Mark/Release; held to TP 5.5 }
type colour = (red, green, blue);
     pint = ^integer;
     rec = record a, b: integer end;
     prec = ^rec;
     bytes = array [1..4] of byte;
     op = function(x, y: integer): integer;
     action = procedure(s: string);
var p, q: pointer; ip: pint; r: rec; rp: prec; i, j: integer;
      l: longint;
    c: char; w: word; b: byte; k: colour; f: op; act: action;
    buf: array [1..8] of byte; ab: bytes absolute l;
      i2: integer absolute j;
{$F+}
function add(x, y: integer): integer; begin add := x + y end;
function mul(x, y: integer): integer; begin mul := x * y end;
procedure say(s: string); begin writeln('say ', s) end;
{$F-}
procedure zap(var x; n: integer);
begin
  fillchar(x, n, 7)
end;
function sum(var x; n: integer): integer;
var s, k: integer;
begin
  s := 0;
  for k := 1 to n do s := s + bytes(x)[k];
  sum := s
end;
function apply(g: op; a, b: integer): integer; begin apply := g(a,
      b) end;
begin
  writeln(integer('A'), ' ', char(66), ' ', byte(300), ' ', word(-1),
      ' ',
          shortint(200), ' ', longint(-1), ' ', ord(colour(2)), ' ',
      boolean(1));
  i := -2; writeln(word(i), ' ', byte(i), ' ', longint(i) * 100000,
      ' ', integer(65535));
  l := $01020304; writeln(ab[1], ab[2], ab[3], ab[4]);
  j := 77; writeln(i2);
  new(ip); ip^ := 42; p := ip; q := p; writeln(pint(q)^, ' ', p = q,
      ' ', p <> nil);
  getmem(p, 8); writeln(p <> nil); rp := p; rp^.a := 5; rp^.b := 6;
  writeln(prec(p)^.a + prec(p)^.b); freemem(p, 8);
  p := @r; prec(p)^.a := 11; writeln(r.a);
  p := addr(i); pint(p)^ := 99; writeln(i);
  fillchar(buf, sizeof(buf), 1); zap(buf[3], 2); writeln(sum(buf, 4),
      ' ', buf[3]);
  move(buf[3], buf[6], 3); for i := 1 to 8 do write(buf[i]); writeln;
  l := 0; move(buf, l, 4); writeln(l);
  f := add; writeln(f(3, 4), ' ', apply(mul, 5, 6), ' ', apply(f, 1,
      2));
  act := say; act('hello');
  writeln(@f = @add, ' ', @f = @mul);
  rec(l).a := 300; writeln(ab[1], ' ', ab[2], ' ', rec(l).a, ' ',
      rec(l).b);
  writeln(sizeof(f), ' ', sizeof(p), ' ', sizeof(act));
  mark(q); new(ip); new(rp); release(q); writeln('released');
  writeln(memavail > 0, ' ', maxavail > 0)
end.
