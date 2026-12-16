program tpsystem;
{ System.name is the standard one, whatever the program makes of it }
type
   integer = char;
var
   x: integer;
   y: system.integer;
procedure inc(var i: system.integer);
begin
   i := i + 10
end;
procedure writeln(i: system.integer);
begin
   system.writeln('mine ', i)
end;
function ord(c: char): system.integer;
begin
   ord := system.ord(c) + 1
end;
begin
   x := 'a';
   y := 1;
   inc(y);
   system.inc(y);
   writeln(y);
   writeln(ord(x));
   system.writeln(x, system.maxint)
end.
