program tppcabs;
{ a variable at a real-mode address is the PC's }
var mode: byte absolute $40:$49;
begin
   writeln(mode)
end.
