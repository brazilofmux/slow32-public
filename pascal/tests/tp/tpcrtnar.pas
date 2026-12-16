program tpcrtnar;
{ windows narrower than the screen scroll, and insert and delete lines,
  and leave what is beside them alone }
uses crt;
var i: integer;
begin
   clrscr;
   for i := 1 to 24 do begin
      write('0123456789abcdefghijklmnopqrstuvwxyz0123');
      write('456789abcdefghijklmnopqrstuvwxyz0123456', ^M^J)
   end;
   window(10, 5, 30, 10);
   for i := 1 to 9 do writeln('row ', i);
   gotoxy(3, 2);
   insline;
   write('ins');
   gotoxy(1, 4);
   delline;
   window(40, 1, 45, 25);
   gotoxy(1, 24);
   write('abcdefghijklmnop');
   clreol;
   window(60, 18, 80, 24);
   clrscr;
   write('this window ends at the last column of the screen, ');
   write('and what is written to it goes round and round, ');
   write('many, many, many times over.', wherex, ' ', wherey);
   writeln;
   write(wherex, ' ', wherey);
   window(1, 12, 80, 16);
   for i := 1 to 7 do writeln(i);
   { a line feed alone goes down, a return alone to the left }
   write('ab', ^J, 'cd', ^M, 'e')
end.
