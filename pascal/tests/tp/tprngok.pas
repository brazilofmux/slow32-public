{$R+}
program tprngok;
{ what $R+ does not check: chr, succ, pred, and inc of a whole type }
type
   day = (mon, tue, wed);
   five = 1..5;
var
   c: char;
   d: day;
   i: integer;
   b: byte;
   x: five;
   s: set of five;
begin
   i := 300;
   c := chr(i);
   writeln(c, ' ', ord(chr(i - 301)));
   c := #255;
   writeln(ord(succ(c)), ' ', succ(c) = #0);
   c := #0;
   writeln(ord(pred(c)));
   c := pred(c);
   inc(c);
   writeln(ord(c));
   d := wed;
   i := ord(succ(d));
   writeln(i);
   d := mon;
   i := ord(pred(d));
   writeln(i);
   d := succ(d);
   inc(d);
   writeln(ord(d));
   b := 255;
   inc(b);
   writeln(b);
   i := maxint;
   inc(i);
   writeln(i);
   x := 5;
   writeln(succ(x));
   dec(x, 4);
   writeln(x);
   i := 7;
   s := [i];
   writeln(i in s)
end.
