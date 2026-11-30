program sets(output);
{ sets: constructors constant and not, + - *, = <> <= >=, in, sets of
  enumerations, chars and subranges }
type color = (red, green, blue, yellow);
     colors = set of color;
     digits = set of 0..9;
var a, b, c: colors; cs: set of char; d: digits; ch: char;
   i, lo, hi: integer;
    col: color;

procedure show(s: colors);
var k: color;
begin
   write('[');
   for k := red to yellow do if k in s then write(ord(k):1);
   writeln(']')
end;

begin
   a := [red, blue];
   b := [blue..yellow];
   show(a); show(b); show(a + b); show(a - b); show(a * b); show([]);
   writeln(ord(a = b):1, ord(a <> b):2, ord([blue] <= b):2,
           ord(b >= [yellow]):2,
           ord(a <= b):2, ord([] <= a):2);
   col := green;
   c := [col, succ(col)];
   show(c);
   cs := ['a'..'z', 'A'..'Z', '_'];
   i := 0;
   for ch := chr(0) to chr(127) do if ch in cs then i := i + 1;
   writeln(i:1, ' ', ord('q' in cs):1, ord('5' in cs):2);
   lo := 3; hi := 6;
   d := [lo..hi, 9];
   for i := 0 to 9 do if i in d then write(i:2);
   writeln;
   d := d - [4, 5];
   for i := 0 to 9 do if i in d then write(i:2);
   writeln;
   writeln(ord(300 in d):1, ord(-1 in d):2);
   if ['x'] * cs <> [] then writeln('x is a letter')
end.
