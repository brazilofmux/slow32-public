{$E+}
program stdname(input, output);
{ hand-checked: input and output can be given names too; otherwise may
  follow a constant with no statement }
var
   t: text;
   c: char;
   i: integer;
begin
   rewrite(t, 'p7std.txt');
   writeln(t, 'xy');
   reset(t);
   writeln('to the console');
   reset(input, 'p7std.txt');
   read(c);
   writeln(c);
   for i := 1 to 2 do
      case i of
         1: otherwise writeln('other ', i:1)
      end;
   rewrite(output, 'p7std.txt');
   writeln('in the file');
   rewrite(output, 'p7std2.txt');
   reset(t, 'p7std.txt');
   halt(ord(t^) - ord('a'))
end.
