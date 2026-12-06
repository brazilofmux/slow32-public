program tpstdio;
{ hand-checked (dos-monster echoes input): Rewrite(Output) and
  Reset(Input) take nothing back.  TP 5.5 neither empties the output
  nor rereads the input }
var s: string;
begin
  writeln('before');
  rewrite(output);
  writeln('after');
  reset(input);
  readln(s);
  writeln('read ', s)
end.
