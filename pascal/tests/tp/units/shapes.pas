unit shapes;
interface
const sides = 4;
type point = record x, y: integer end;
var count: integer;
    origin: point;
function area(w, h: integer): longint;
procedure move(var p: point; dx, dy: integer);
implementation
var hidden: integer;
function area(w, h: integer): longint;
begin
  inc(count); area := w * h
end;
procedure move;
begin
  inc(count); p.x := p.x + dx; p.y := p.y + dy
end;
begin
  count := 100; origin.x := 1; origin.y := 2; hidden := 7;
  writeln('shapes init')
end.
