unit dice;
{ a unit drawing on random: RandSeed is the program's own, one
  sequence for the unit and the program }
interface
function roll: integer;
implementation
function roll: integer;
begin
   roll := random(6) + 1
end;
end.
