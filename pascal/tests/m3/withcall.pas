program withcall(output);
{ a with statement's fields as call arguments, in calls nested in calls,
  with registers live around them (the with record's address must
  survive the spill); a goto out of a with statement, and the stack
  after it }
label 1;
type rec = record a, b: integer; s: packed array [1..3] of char end;
     pr = ^rec;
var r: rec; p: pr; arr: array [1..3] of rec; i, k: integer;

function add3(x, y, z: integer): integer;
begin
   add3 := x + y + z
end;

function twice(x: integer): integer;
begin
   twice := 2 * x
end;

begin
   r.a := 1; r.b := 2; r.s := 'abc';
   with r do writeln(add3(a, b, twice(a + b)):1, ' ', add3(51, 1, a):1);
   new(p);
   p^.a := 10; p^.b := 20;
   with p^ do writeln(add3(twice(a), b, add3(a, b, twice(b))):1);
   for i := 1 to 3 do begin arr[i].a := i; arr[i].b := i * i end;
   k := 0;
   for i := 1 to 3 do
      with arr[i] do k := k + add3(a, b, twice(add3(i, a, b)));
   writeln(k:1);
   for i := 1 to 3 do
      with arr[i] do
         if b > 3 then goto 1;
1: writeln('out at ', i:1);
   with arr[2] do writeln(a:1, ' ', b:1)
end.
