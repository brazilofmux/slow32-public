program tplex;
{ Turbo's tokens: no blank needed between a number and a word, 1.e3, a
  character code's low byte, control characters in a string }
var i: integer;
begin
   for i := 1to 3do write(i);
   writeln;
   writeln(1.e3);
   writeln(ord(#256), ' ', ord(#321), ' ', ord(#$141));
   writeln('a	b'#9'	', length('	'))
end.
