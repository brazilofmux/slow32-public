program tpvar;
{ $V+ (the default): a var string parameter takes a string of its
  very length; TP 5.5: error 26 }
procedure p(var x: string);
begin
end;
var s: string[10];
begin
   p(s)
end.
