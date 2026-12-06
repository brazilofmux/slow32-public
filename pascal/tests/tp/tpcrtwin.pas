program tpcrtwin;
{ hand-checked: InsLine inside a window scrolls that window's rows }
uses crt;
begin
   clrscr;
   window(1, 3, 40, 5);
   writeln('one');
   writeln('two');
   writeln('three');
   gotoxy(1, 1);
   insline;
   writeln('new');
   window(1, 1, 80, 25);
   gotoxy(1, 1);
   writeln('done')
end.
