{$E+}
program fortran(output);
{ SLOW-32 has no fortran linkage }
function dgamma(x: real): real; fortran;
begin
   writeln(dgamma(2.0))
end.
