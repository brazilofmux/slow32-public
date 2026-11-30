{$E+}
program extnested(output);
{ external routines are outermost }
procedure outer;
   procedure p; external;
begin
   p
end;
begin
   outer
end.
