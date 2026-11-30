unit dos;
{ Turbo Pascal's Dos unit, the parts that mean something on SLOW-32:
  the date and time, the environment, file names taken apart
  (\, / and : all separate them), packed DOS times.  The C side is in
  runtime/p7rt.c. }
interface
const
   readonly = $01; hidden = $02; sysfile = $04; volumeid = $08;
   directory = $10; archive = $20; anyfile = $3F;
type
   pathstr = string[79];
   dirstr = string[67];
   namestr = string[8];
   extstr = string[4];
   datetime = record
                 year, month, day, hour, min, sec: word
              end;
   registers = record
                  case integer of
                     0: (ax, bx, cx, dx, bp, si, di, ds, es,
                         flags: word);
                     1: (al, ah, bl, bh, cl, ch, dl, dh: byte)
               end;
var
   doserror: integer;
procedure getdate(var year, month, day, dayofweek: word);
procedure gettime(var hour, minute, second, sec100: word);
procedure setdate(year, month, day: word);
procedure settime(hour, minute, second, sec100: word);
function dosversion: word;
function envcount: integer;
function envstr(index: integer): string;
function getenv(envvar: string): string;
procedure fsplit(path: pathstr; var dir: dirstr; var name: namestr;
                 var ext: extstr);
procedure packtime(var t: datetime; var p: longint);
procedure unpacktime(p: longint; var t: datetime);
procedure intr(intno: byte; var regs: registers);
procedure msdos(var regs: registers);
implementation
var cursorshape: word;
{ No PC is under SLOW-32.  Of the BIOS, only INT 10h's cursor shape
  means something (AH 1 sets it, a shape with bit 13 hides it; AH 3
  reads it), through ANSI's cursor hide and show; the rest is no-op. }
procedure intr(intno: byte; var regs: registers);
begin
   if intno = $10 then
      if regs.ah = 1 then begin
         cursorshape := regs.cx;
         if regs.cx and $2000 <> 0 then write(#27'[?25l')
         else write(#27'[?25h')
      end else if regs.ah = 3 then
         regs.cx := cursorshape
end;
procedure msdos(var regs: registers);
begin
end;
procedure dosgetdate(var y, m, d, w: word); external;
procedure dosgettime(var h, m, s, c: word); external;
function dosenvcount: integer; external;
function dosenvstr(index: integer): string; external;
function dosgetenv(name: string): string; external;
procedure getdate(var year, month, day, dayofweek: word);
begin
   dosgetdate(year, month, day, dayofweek)
end;
procedure gettime(var hour, minute, second, sec100: word);
begin
   dosgettime(hour, minute, second, sec100)
end;
procedure setdate(year, month, day: word);
begin
   doserror := 5         { the clock is the host's }
end;
procedure settime(hour, minute, second, sec100: word);
begin
   doserror := 5
end;
function dosversion: word;
begin
   dosversion := 5       { DOS 5.0, minor in the high byte }
end;
function envcount: integer; begin envcount := dosenvcount end;
function envstr(index: integer): string;
begin
   envstr := dosenvstr(index)
end;
function getenv(envvar: string): string;
begin
   getenv := dosgetenv(envvar)
end;
procedure fsplit(path: pathstr; var dir: dirstr; var name: namestr;
                 var ext: extstr);
var i, d, e: integer;
begin
   d := 0;
   for i := 1 to length(path) do
      if (path[i] = '\') or (path[i] = '/') or (path[i] = ':') then
         d := i;
   dir := copy(path, 1, d);
   { the extension from the first dot after the directory, as TP 5.5
     has it: a.b.c is a and .b.c }
   e := 0;
   for i := length(path) downto d + 1 do
      if path[i] = '.' then e := i;
   if e = 0 then begin
      name := copy(path, d + 1, 255);
      ext := ''
   end else begin
      name := copy(path, d + 1, e - d - 1);
      ext := copy(path, e, 255)
   end
end;
procedure packtime(var t: datetime; var p: longint);
var dt, tm: longint;
begin
   dt := t.year;
   dt := (dt - 1980) shl 9 + t.month shl 5 + t.day;
   tm := t.hour;
   tm := tm shl 11 + t.min shl 5 + t.sec div 2;
   p := dt shl 16 + tm
end;
procedure unpacktime(p: longint; var t: datetime);
begin
   t.year := (p shr 25) and 127 + 1980;
   t.month := (p shr 21) and 15;
   t.day := (p shr 16) and 31;
   t.hour := (p shr 11) and 31;
   t.min := (p shr 5) and 63;
   t.sec := (p and 31) * 2
end;
begin
   doserror := 0;
   cursorshape := $0607
end.
