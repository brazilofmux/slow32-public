{$R+}
program tprinc;
{ with $R+ inc is checked for a subrange }
var x: 1..5;
begin
   x := 4;
   inc(x);
   writeln(x);
   inc(x);
   writeln(x)
end.
