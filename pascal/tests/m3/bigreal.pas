program bigreal(input, output);
{ hand-checked: a real past the range of a double is an error
  (read of 1e9999); exit status 2.  The message is on the error
  stream, which the harness does not keep }
var r: real;
begin
   read(r);
   writeln('reached ', r:1:1)
end.
