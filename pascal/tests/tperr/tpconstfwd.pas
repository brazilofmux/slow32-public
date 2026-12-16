program tpconstfwd;
{ a const parameter is one in a forward routine's body too }
procedure p(const n: integer); forward;
procedure p(const n: integer);
begin
   n := 1
end;
begin
   p(2)
end.
