program listoff(output);
{ the listing turned on part way lists the line holding $L+; the
  line holding $L- was listed when read, before it took effect }
begin
   {$L+} writeln('a');
   {$L-} writeln('b');
   writeln(nothing)
end.
