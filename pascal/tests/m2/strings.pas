program strings(output);
{ string constants and packed arrays of char: assignment, comparison,
  write, as value and variable parameters }
type str8 = packed array [1..8] of char;
var a, b: str8; i: integer;

procedure upcase(var s: str8);
var k: integer;
begin
   for k := 1 to 8 do
      if (s[k] >= 'a') and (s[k] <= 'z') then
         s[k] := chr(ord(s[k]) - 32)
end;

function count(s: str8; c: char): integer;
var k, n: integer;
begin
   n := 0;
   for k := 1 to 8 do if s[k] = c then n := n + 1;
   count := n
end;

begin
   a := 'banana  ';
   b := a;
   upcase(b);
   writeln(a, '|', b, '|');
   writeln(count(a, 'a'):1, ' ', count(b, 'A'):1);
   writeln(ord(a < b):1, ord(a > b):2, ord(a = 'banana  '):2,
           ord('apple   ' < a):2);
   for i := 8 downto 1 do write(a[i]);
   writeln
end.
