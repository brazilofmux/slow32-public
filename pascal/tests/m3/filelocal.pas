program filelocal(output);
{ hand-checked: FPC does not set such files up.
  files inside a local array and a local record, set up
  and closed at each call; the stack is dirtied between }
type r = record k: integer; f: text end;
var i: integer;
procedure dirty; var a: array [1..500] of integer; i: integer;
begin for i := 1 to 500 do a[i] := 77777 end;
procedure p(n: integer);
var a: array [1..2] of text; x: r; c: char;
begin
   rewrite(a[2]); writeln(a[2], 'a', n:1); reset(a[2]);
   while not eoln(a[2]) do begin read(a[2], c); write(c) end;
   rewrite(x.f); writeln(x.f, 'b', n:1); reset(x.f);
   while not eoln(x.f) do begin read(x.f, c); write(c) end;
   writeln
end;
begin for i := 1 to 30 do begin dirty; p(i) end end.
