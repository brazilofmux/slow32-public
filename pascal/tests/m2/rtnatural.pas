program rtnatural(output);
{ hand-checked: a subrange reaching maxint (0..maxint, as Pascal-P4
  declares its addresses) is checked without its width, maxint + 1,
  overflowing; a negative value is a run-time error, exit status 2 }
type natural = 0..maxint;
     wide = -1..maxint;
var a: natural; w: wide; i: integer;
procedure align(var flc: natural);
var k, l: integer;
begin
   k := 4;
   l := flc - 1;
   flc := l + k - (k + l) mod k
end;
begin
   a := 5;
   align(a);
   writeln(a:1);
   a := maxint;
   writeln(a:1);
   w := -1;
   writeln(w:1);
   w := maxint;
   writeln(w:1);
   i := 0;
   a := i;
   writeln(a:1);
   i := -1;
   a := i;
   writeln('not reached')
end.
