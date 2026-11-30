program enums(output);
{ enumerations and subranges: ord, succ, pred, for, case, comparisons }
type color = (red, green, blue, yellow);
     small = 1..10;
     lower = 'a'..'z';
     warm = red..green;
var c: color; s: small; l: lower; w: warm; i: integer;
begin
   for c := red to yellow do write(ord(c):2);
   writeln;
   for c := yellow downto red do
      case c of
         red: write('red ');
         green, blue: write('green-or-blue ');
         yellow: write('yellow ')
      end;
   writeln;
   c := green;
   writeln(ord(succ(c)):1, ' ', ord(pred(c)):1, ' ', ord(c > red):1,
           ' ', ord(c < blue):1);
   s := 5;
   i := s * 2 + 1;
   writeln(i:1, ' ', s:1);
   for s := 8 to 10 do write(s:3);
   writeln;
   l := 'm';
   writeln(l, succ(l), pred(l), ' ', ord(l) - ord('a'):1);
   w := red;
   if w = red then writeln('warm red')
end.
