program dotid(output);
{ 1..exp is a range, and 1.) closes a set or index: the e is not
  an exponent of the 1 }
const exp = 3;
var a: array [1..exp] of char;
begin
   a[1] := 'a';
   a[2] := 'b';
   a[3] := 'c';
   a[1.) := 'z';
   writeln(a[1], a[2], a[3])
end.
