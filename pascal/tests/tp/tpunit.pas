program tpunit;
{ Turbo units: one unit (units/shapes.pas) with constants, a type,
  variables and routines in its interface and an initialisation; the
  program's own count hides the unit's, and shapes.count reaches it }
uses shapes;
var p: point; count: integer;
begin
   writeln('main ', shapes.count, ' ', sides);
   p := origin;
   move(p, 5, 5);
   writeln(p.x, ' ', p.y, ' ', area(3, 4));
   count := 1;
   writeln(count, ' ', shapes.count)
end.
