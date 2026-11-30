{ no program heading: Turbo Pascal lets it be left out }
type small = 1..10;
var s: small; i, j: integer; a: array [1..3] of integer;
begin
   { a case that matches nothing does nothing }
   for i := 1 to 4 do
      case i of
         1: writeln('one');
         3: writeln('three')
      end;
   { mod is the remainder, with the dividend's sign }
   writeln(-7 mod 2, ' ', 7 mod -2, ' ', -7 mod -2, ' ', 7 mod 2);
   i := -7; j := 2;
   writeln(i mod j, ' ', i div j, ' ', -i mod -j);
   { range checks are off unless asked for }
   i := 20;
   s := i;
   writeln(s);
   for i := 1 to 3 do a[i] := i * i;
   writeln(a[1] + a[2] + a[3])
end.
