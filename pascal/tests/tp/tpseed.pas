program tpseed;
{ RandSeed is one variable, the program's: a unit's random and the
  program's draw from one sequence; ParamCount and ParamStr with no
  arguments }
uses dice;
var i: integer;
begin
   RandSeed := 42;
   for i := 1 to 4 do write(roll, ' ', random(100), ' ');
   writeln;
   writeln(RandSeed);
   writeln(ParamCount, ' [', ParamStr(1), '] [', ParamStr(2), ']')
end.
