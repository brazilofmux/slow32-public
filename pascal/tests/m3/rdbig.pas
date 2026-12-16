program rdbig(output);
{ hand-checked: a number too large for a real is told as that }
var
   t: text;
   r: real;
begin
   rewrite(t);
   writeln(t, '1e400');
   reset(t);
   read(t, r)
end.
