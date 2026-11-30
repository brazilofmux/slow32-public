program tpcrt;
{ Turbo's Crt, held to TP 5.5's screen: clrscr, gotoxy, wherex and
  wherey (in a write statement they see its start, as TP's buffered
  Crt has it), colours, a window with its own clrscr and wrapping,
  clreol, insline and delline, writing past the last line }
uses crt;
var i: integer;
begin
   clrscr;
   writeln('first line');
   gotoxy(10, 5);
   writeln('at 10,5 ', wherex, ' ', wherey);
   writeln('after: ', wherex, ' ', wherey);
   textcolor(yellow);
   textbackground(blue);
   write('coloured');
   normvideo;
   writeln(' plain');
   gotoxy(30, 8);
   write('a long line that will be cleared from here');
   gotoxy(50, 8);
   clreol;
   window(20, 10, 39, 14);
   clrscr;
   write('in the window, a line long enough to wrap twice over');
   writeln;
   writeln('x=', wherex, ' y=', wherey);
   window(1, 1, 80, 25);
   gotoxy(1, 16);
   writeln('line 16');
   writeln('line 17');
   writeln('line 18');
   gotoxy(1, 17);
   insline;
   writeln('inserted');
   gotoxy(1, 19);
   delline;
   gotoxy(1, 21);
   for i := 1 to 79 do write(chr(ord('a') + i mod 26));
   write('!');
   writeln('next');
   gotoxy(1, 24);
   for i := 1 to 4 do writeln('scroll ', i)
end.
