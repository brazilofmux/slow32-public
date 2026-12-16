program rdivzero(output);
{ hand-checked: x / 0 is an error (ISO 6.7.2.2), not an infinity }
var x: real;
begin
   x := 0;
   writeln(x / 2);
   x := 1 / x
end.
