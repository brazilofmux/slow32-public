program tpread;
{ hand-checked: read of a Turbo string takes the line up to its end
  (not the end itself), cut to the string's length; dos-monster
  echoes console input, so TP's output is not recorded here }
var s: string; short: string[4]; n: integer;
begin
   readln(s);
   writeln('[', s, '] ', length(s));
   read(short);
   writeln('[', short, ']');
   readln(s);
   writeln('[', s, ']');
   readln(s);
   writeln('[', s, '] ', length(s));
   read(n);
   readln(s);
   writeln(n, ' [', s, ']')
end.
