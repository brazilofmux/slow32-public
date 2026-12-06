program rewout(output);
{ rewrite(output) is implementation-defined (6.10).  p7 takes
  nothing back, as it cannot from a pipe, so a file answers as a pipe
  would; FPC and TP do the same }
begin
   writeln('gone');
   rewrite(output);
   writeln('kept')
end.
