program tpasgio;
{ assign names Input or Output, and reset or rewrite then opens the
  file named, as TP 5.5 does: 2 for a missing file, else redirection }
var s: string; f: text; r: integer;
begin
  writeln('start');
  {$I-} assign(input, 'TPASGN.DAT');
  reset(input); {$I+}
  r := IOResult;
  writeln('missing ', r);
  assign(f, 'TPASGI.DAT'); rewrite(f);
  writeln(f, 'from the file'); close(f);
  assign(input, 'TPASGI.DAT'); reset(input);
  readln(s);
  writeln('read ', s);
  assign(output, 'TPASGO.DAT'); rewrite(output);
  writeln('to the file');
  close(output);
  assign(output, ''); rewrite(output);
  assign(f, 'TPASGO.DAT'); reset(f); readln(f, s); close(f);
  writeln('out held ', s)
end.
