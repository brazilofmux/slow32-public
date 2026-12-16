program tptags;
{ Turbo: a variant label may be repeated, and a constant succ or pred
  may leave its type }
type
   t = record
          case integer of
             1: (a: integer);
             1: (b: char)
       end;
   c = (r, g, b);
var
   x: t;
begin
   x.a := 65;
   writeln(x.b);
   writeln(ord(pred(r)), ' ', ord(succ(b)), ' ', ord(succ(true)))
end.
