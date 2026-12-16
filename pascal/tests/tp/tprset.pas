{$R+}
program tprset;
{ with $R+ an element past 255 is an error }
var b: set of byte; i: integer;
begin
   i := 255;
   b := [i];
   writeln(i in b);
   i := 256;
   writeln(i in b)
end.
