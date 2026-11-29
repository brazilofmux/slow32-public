program records(output);
{ records: fields, nesting, variants, with, records in arrays, copies }
type point = record x, y: integer end;
     shape = (circle, rect);
     fig = record
              origin: point;
              name: packed array [1..4] of char;
              case kind: shape of
                 circle: (radius: integer);
                 rect: (w, h: integer)
           end;
var p, q: point; f: fig; figs: array [1..3] of fig; i, area: integer;

procedure move(var pt: point; dx, dy: integer);
begin
   with pt do begin
      x := x + dx;
      y := y + dy
   end
end;

begin
   p.x := 1; p.y := 2;
   q := p;
   move(q, 10, 20);
   writeln(p.x:1, ' ', p.y:1, ' ', q.x:1, ' ', q.y:1);
   f.origin := q;
   f.name := 'box1';
   f.kind := rect;
   f.w := 3; f.h := 4;
   with f, origin do
      writeln(name, ' ', x:1, ' ', y:1, ' ', w * h:1);
   for i := 1 to 3 do
      with figs[i] do begin
         origin.x := i; origin.y := -i;
         if odd(i) then begin kind := circle; radius := i * 2 end
         else begin kind := rect; w := i; h := i + 1 end
      end;
   area := 0;
   for i := 1 to 3 do
      with figs[i] do
         case kind of
            circle: area := area + 3 * radius * radius;
            rect: area := area + w * h
         end;
   writeln(area:1, ' ', figs[2].origin.y:1)
end.
