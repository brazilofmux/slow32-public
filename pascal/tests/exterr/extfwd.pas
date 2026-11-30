{$E+}
program extfwd(output);
{ a forward routine's body is not external }
procedure p; forward;
procedure p; external;
begin
end.
