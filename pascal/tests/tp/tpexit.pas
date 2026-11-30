{$F+}
program tpexit;
{ exit procedures: the chain run on a run-time error, last installed
  first; one that clears ErrorAddr has dealt with it (no message), and
  its ExitCode is the status }
var old, old2: pointer; i, z: integer;
procedure first;
begin
  writeln('first: ', exitcode, ' ', erroraddr <> nil);
  if exitcode = 200 then begin
    writeln('handled');
    erroraddr := nil;
    exitcode := 7
  end;
  exitproc := old
end;
procedure second;
begin
  writeln('second: ', exitcode);
  exitproc := old2
end;
begin
  old := exitproc; exitproc := @first;
  old2 := exitproc; exitproc := @second;
  writeln('main');
  z := 0;
  i := 10 div z;
  writeln('not reached')
end.
