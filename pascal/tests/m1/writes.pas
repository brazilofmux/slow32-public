program writes(output);
{ write: field widths, strings wider and narrower than their fields }
var i: integer; b: boolean;
begin
   writeln('[', 'abc':5, ']', '[', 'abcdef':3, ']', '[', 'x':4, ']');
   writeln('[', 42:6, ']', '[', -42:6, ']', '[', 42:1, ']', '[', -42:2,
           ']', '[', 0:3, ']');
   i := 7;
   writeln('[', i:i, ']', '[', 'pad':i, ']');
   writeln('it''s', ' ''quoted''');
   writeln('[', 'a':1, 'b':2, ']');
   write('no newline yet');
   writeln;
   writeln
end.
