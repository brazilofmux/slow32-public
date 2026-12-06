program rewout(output);
{ hand-checked: rewrite(output) truncates what was already written.
  FPC leaves the earlier line in place }
begin
   writeln('gone');
   rewrite(output);
   writeln('kept')
end.
