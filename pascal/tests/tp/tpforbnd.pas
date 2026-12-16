program tpforbnd;
{ a for statement's bounds are assigned to its variable: cut to its
  width, or checked under R+ }
var
   b: byte; s: shortint; w: word; i, n: integer; l: longint;
   k: 1..5;
begin
   i := 300; n := 0;
   for b := 1 to i do inc(n);
   writeln(n);
   n := 0;
   for b := i to 50 do inc(n);
   writeln(n);
   i := 200; n := 0;
   for s := -60 to i do inc(n);
   writeln(n);
   i := -1; n := 0;
   for w := 65530 to i do inc(n);
   writeln(n);
   l := 70000; n := 0;
   for i := 1 to l do inc(n);
   writeln(n);
   n := 0;
   for i := l downto 4460 do inc(n);
   writeln(n);
{$R+}
   i := 9;
   for k := i to 1 do writeln('not run');
   writeln('not reached')
end.
