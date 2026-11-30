unit middle;
interface
uses base;
type pair = record c: colour; n: name end;
var last: pair;
procedure remember(c: colour; const_n: name);
function which: name;
function describe: name;
implementation
uses helper;
procedure remember(c: colour; const_n: name);
begin
  last.c := c; last.n := shout(const_n); tick
end;
function which: name; begin which := 'middle' end;
function describe: name;
begin
  describe := last.n + '/' + chr(ord('0') + ord(last.c)) + '/' +
              greeting
end;
end.
