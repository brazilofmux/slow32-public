program tpcast;
{ a variable seen as a type of another size; TP 5.5: error 61 }
type r = record a, b: integer end;
var b: array [1..8] of byte;
begin
   r(b).a := 1
end.
