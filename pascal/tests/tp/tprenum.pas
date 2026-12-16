{$R+}
program tprenum;
{ with $R+ the last constant has no successor to assign }
var d: (mon, tue, wed);
begin
   d := tue;
   d := succ(d);
   writeln(ord(d));
   d := succ(d);
   writeln(ord(d))
end.
