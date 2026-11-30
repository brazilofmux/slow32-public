program tpkeys;
{ hand-checked: Crt's ReadKey from piped input: characters as they
  come, an arrow key's escape sequence as 0 and its scan code, TP's
  way (the up arrow: 0, 72); KeyPressed while keys wait, and at the end
  of the input (no key will come: true, and ReadKey gives ^Z, 26) }
uses crt;
var c: char; i: integer;
begin
   writeln(keypressed);
   for i := 1 to 5 do begin
      c := readkey;
      write(ord(c), ' ')
   end;
   writeln;
   writeln(keypressed, ' ', ord(readkey))
end.
