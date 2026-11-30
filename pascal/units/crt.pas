unit crt;
{ Turbo Pascal's Crt unit, for p7 on an ANSI terminal (the C side is
  in runtime/p7rt.c).  The screen is 80 by 25, as TP's; the colours
  are DOS's, sent as ANSI's; ReadKey gives 0 and a scan code for the
  keys that are not characters, as TP does.  Sound has no speaker. }
interface
const
   bw40 = 0; co40 = 1; bw80 = 2; co80 = 3; mono = 7;
   c40 = co40; c80 = co80;
   font8x8 = 256;      { 43 or 50 lines on the PC; the screen here
                         stays 25 }
   black = 0; blue = 1; green = 2; cyan = 3; red = 4; magenta = 5;
   brown = 6; lightgray = 7; darkgray = 8; lightblue = 9;
   lightgreen = 10; lightcyan = 11; lightred = 12;
   lightmagenta = 13; yellow = 14; white = 15; blink = 128;
var
   textattr: byte;
   checkbreak, checkeof, directvideo, checksnow: boolean;
   lastmode, windmin, windmax: word;
procedure assigncrt(var f: text);
procedure clreol;
procedure clrscr;
procedure delay(ms: word);
procedure delline;
procedure gotoxy(x, y: byte);
procedure highvideo;
procedure insline;
function keypressed: boolean;
procedure lowvideo;
procedure normvideo;
procedure nosound;
function readkey: char;
procedure sound(hz: word);
procedure textbackground(color: byte);
procedure textcolor(color: byte);
procedure textmode(mode: integer);
function wherex: byte;
function wherey: byte;
procedure window(x1, y1, x2, y2: byte);
implementation
var startattr: byte;
procedure crtinit(var attr: byte); external;
procedure crtclreol; external;
procedure crtclrscr; external;
procedure crtdelay(ms: integer); external;
procedure crtdelline; external;
procedure crtgotoxy(x, y: integer); external;
procedure crtinsline; external;
function crtkeypressed: boolean; external;
function crtreadkey: char; external;
function crtwhx: integer; external;
function crtwhy: integer; external;
procedure crtwindow(x1, y1, x2, y2: integer); external;
procedure assigncrt(var f: text); begin assign(f, '') end;
procedure clreol; begin crtclreol end;
procedure clrscr; begin crtclrscr end;
procedure delay(ms: word); begin crtdelay(ms) end;
procedure delline; begin crtdelline end;
procedure gotoxy(x, y: byte); begin crtgotoxy(x, y) end;
procedure highvideo; begin textattr := textattr or 8 end;
procedure insline; begin crtinsline end;
function keypressed: boolean; begin keypressed := crtkeypressed end;
procedure lowvideo; begin textattr := textattr and $F7 end;
procedure normvideo; begin textattr := startattr end;
procedure nosound; begin end;
function readkey: char; begin readkey := crtreadkey end;
procedure sound(hz: word); begin end;
procedure textbackground(color: byte);
begin
   textattr := (textattr and $8F) or ((color and 7) shl 4)
end;
procedure textcolor(color: byte);
begin
   textattr := (textattr and $70) or (color and $8F)
end;
procedure textmode(mode: integer);
begin
   lastmode := mode;
   window(1, 1, 80, 25);
   normvideo;
   clrscr
end;
function wherex: byte; begin wherex := crtwhx end;
function wherey: byte; begin wherey := crtwhy end;
procedure window(x1, y1, x2, y2: byte);
begin
   if (x1 >= 1) and (y1 >= 1) and (x2 <= 80) and (y2 <= 25) and
      (x1 <= x2) and (y1 <= y2) then begin
      windmin := (y1 - 1) * 256 + x1 - 1;
      windmax := (y2 - 1) * 256 + x2 - 1;
      crtwindow(x1, y1, x2, y2)
   end
end;
begin
   textattr := lightgray;
   startattr := textattr;
   lastmode := co80;
   windmin := 0;
   windmax := 24 * 256 + 79;
   checkbreak := true;
   checkeof := false;
   directvideo := true;
   checksnow := false;
   crtinit(textattr)
end.
