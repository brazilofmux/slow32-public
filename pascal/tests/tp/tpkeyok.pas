program tpkeyok;
{ hand-checked: with no terminal, KeyPressed polls and does not
  wait.  An empty input is at its end, so a key is pending and
  ReadKey would return ^Z }
uses crt;
begin
   writeln(keypressed)
end.
