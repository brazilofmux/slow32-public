{$M 16384,0,655360}
program tphead(input, output, data, more);
{ a heading's parameters are passed over; $M is taken; $R+ checks a
  subrange, and the error is Turbo's 201 }
{$R+,S-,B-,V+}
type small = 1..10;
var s: small; i: integer;
begin
   i := 5;
   s := i;
   writeln(s);
   i := 20;
   s := i;
   writeln('not reached')
end.
