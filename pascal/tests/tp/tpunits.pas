program tpunits;
{ Turbo units, several: base, middle (which uses base in its interface
  and helper in its implementation) and helper; initialised in order,
  middle having none; a name two units export is the last one's, and
  base.which and middle.which reach each; typed constants, strings and
  enumerations across units }
uses base, middle, helper;
var p: pair; k: colour;
begin
   writeln('main ', calls, ' ', ticks, ' ', limit);
   remember(blue, 'abc');
   remember(green, greeting);
   writeln(describe, ' ', calls, ' ', ticks);
   writeln(which, ' ', base.which, ' ', middle.which);
   p := last;
   writeln(p.n, ' ', ord(p.c));
   for k := red to blue do write(ord(k));
   writeln;
   greeting := 'bye';
   writeln(describe)
end.
