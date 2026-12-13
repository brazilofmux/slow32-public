(*$E+*)
program haltn(output);
{ halt(n) (Pascal/VS, Stanford Pascal), taken under $E+: the program
  ends there with n as its exit status; a halt of the program's own
  would be called instead; hand-checked }
procedure show(n: integer);
begin
   writeln('show ', n:1)
end;
begin
   show(1);
   halt(8);
   show(2)
end.
