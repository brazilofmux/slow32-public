program bpopen;
{ BP 7's open arrays: value (a copy), var and const; passed on from
  one open array to another; of records and strings; any index type
  for the actual; High of each }
type pt = record x, y: integer end;
     name = string[10];
var a: array [1..6] of integer; c: array ['a'..'d'] of integer;
    ps: array [0..2] of pt; ns: array [5..7] of name; i: integer;
function total(const v: array of integer): longint;
var t: longint; k: integer;
begin
   t := 0;
   for k := 0 to High(v) do t := t + v[k];
   total := t
end;
function twicesum(v: array of integer): longint;
var k: integer;
begin
   for k := Low(v) to High(v) do v[k] := v[k] * 2;
   twicesum := total(v)
end;
procedure setall(var v: array of integer; x: integer);
var k: integer;
begin
   for k := 0 to High(v) do v[k] := x * (k + 1)
end;
function far(const p: array of pt): integer;
var k, m: integer;
begin
   m := 0;
   for k := 0 to High(p) do
      if p[k].x + p[k].y > m then m := p[k].x + p[k].y;
   far := m
end;
procedure show(const n: array of name);
var k: integer;
begin
   for k := High(n) downto 0 do write(n[k], ' ');
   writeln(High(n))
end;
function longest(const s: string): integer;
begin
   longest := length(s)
end;
begin
   setall(a, 3);
   setall(c, 10);
   writeln(total(a), ' ', total(c), ' ', twicesum(a), ' ',
           total(a));
   writeln(High(a), ' ', Low(a), ' ', High(c) = 'd', ' ',
           High(ns));
   for i := 0 to 2 do begin
      ps[i].x := i * 3;
      ps[i].y := 10 - i
   end;
   writeln(far(ps));
   ns[5] := 'five';
   ns[6] := 'six';
   ns[7] := 'seven';
   show(ns);
   writeln(longest('hello'), ' ', longest(ns[7]), ' ',
           longest('a' + 'bc'))
end.
