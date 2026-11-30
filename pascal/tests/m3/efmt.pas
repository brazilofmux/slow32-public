program efmt(output);
{ hand-checked (it matches P5's own output): real output in
  floating-point form (ISO 6.9.3.4.1): a sign (minus or space), a digit,
  a point, digits, "e", a sign and the exponent; P5's default width of
  22 and its two-digit exponent }
var r: real; i: integer;
begin
   writeln(1.234567890123456789);
   writeln(-1.5, 0.0);
   r := 1.23456789;
   for i := 1 to 14 do writeln(r: i);
   writeln(1e100: 12, -1e-100: 12, 6.02214076e23: 15)
end.
