{$E+}
program rtfname(output);
{ hand-checked: reset of a name no file has is a run-time error, exit
  status 2 }
var f: text;
begin
   writeln('before');
   reset(f, 'p7none.txt');
   writeln('not reached')
end.
