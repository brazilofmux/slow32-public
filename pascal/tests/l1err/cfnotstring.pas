program cfnotstring(output);
var x: packed array [1..3] of char;
procedure p(var a: packed array [lo..hi: integer] of char);
begin writeln(a) end;
begin x := 'abc'; p(x) end.
