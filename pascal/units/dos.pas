unit dos;
{ Turbo Pascal's Dos unit, the parts that mean something on SLOW-32:
  the date and time, the environment, file names taken apart
  (\, / and : all separate them), packed DOS times, the directory
  search, files' attributes and times, FSearch and FExpand.  The C side
  is in runtime/p7rt.c.  Not the PC's: Intr, MsDos, Registers, the
  interrupt vectors, Keep, Exec and SwapVectors are refused by name
  (docs/plans/swag.md, S2). }
interface
const
   readonly = $01; hidden = $02; sysfile = $04; volumeid = $08;
   directory = $10; archive = $20; anyfile = $3F;
   fmclosed = $D7B0; fminput = $D7B1; fmoutput = $D7B2; fminout = $D7B3;
type
   pathstr = string[79];
   dirstr = string[67];
   namestr = string[8];
   extstr = string[4];
   datetime = record
                 year, month, day, hour, min, sec: word
              end;
   { a file variable's own record, as TP lays it out: the run-time keeps
     Handle, Mode, RecSize or BufSize and Name; a text file whose
     OpenFunc is a program's is a device driver's (docs/plans/swag.md,
     S5) }
   filerec = record
                handle, mode, recsize: word;
                private: array [1..26] of byte;
                userdata: array [1..16] of byte;
                name: array [0..79] of char
             end;
   textbuf = array [0..127] of char;
   textrec = record
                handle, mode, bufsize, private, bufpos, bufend: word;
                bufptr: ^textbuf;
                openfunc, inoutfunc, flushfunc, closefunc: pointer;
                userdata: array [1..16] of byte;
                name: array [0..79] of char;
                buffer: textbuf
             end;
   searchrec = record
                  fill: array [1..21] of byte;
                  attr: byte;
                  time: longint;
                  size: longint;
                  name: string[12]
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
procedure getcbreak(var break: boolean);
procedure setcbreak(break: boolean);
procedure getverify(var verify: boolean);
procedure setverify(verify: boolean);
procedure findfirst(path: pathstr; attr: word; var s: searchrec);
procedure findnext(var s: searchrec);
procedure getfattr(var f; var attr: word);
procedure setfattr(var f; attr: word);
procedure getftime(var f; var time: longint);
procedure setftime(var f; time: longint);
function fsearch(path: pathstr; dirlist: string): pathstr;
function fexpand(path: pathstr): pathstr;
function diskfree(drive: byte): longint;
function disksize(drive: byte): longint;
implementation
var cbreak, verifying: boolean;
procedure dosgetdate(var y, m, d, w: word); external;
procedure dosgettime(var h, m, s, c: word); external;
function dosenvcount: integer; external;
function dosfindfirst(var path: pathstr; attr: integer;
                      var s: searchrec): integer; external;
function dosfindnext(var s: searchrec): integer; external;
function dosgetfattr(var f; var attr: word): integer; external;
function dossetfattr(var f; attr: integer): integer; external;
function dosgetftime(var f; var time: longint): integer; external;
function dosexists(var path: pathstr): boolean; external;
function dosfexpand(var path: pathstr): pathstr; external;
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
{ the search's matches sorted by name; plain and read-only files
  always, directories and hidden (dot) files when attr asks }
procedure findfirst(path: pathstr; attr: word; var s: searchrec);
begin
   doserror := dosfindfirst(path, attr, s)
end;
procedure findnext(var s: searchrec);
begin
   doserror := dosfindnext(s)
end;
procedure getfattr(var f; var attr: word);
begin
   doserror := dosgetfattr(f, attr)
end;
{ of the attributes, only read-only means something here }
procedure setfattr(var f; attr: word);
begin
   doserror := dossetfattr(f, attr)
end;
procedure getftime(var f; var time: longint);
begin
   doserror := dosgetftime(f, time)
end;
{ the host keeps its files' times }
procedure setftime(var f; time: longint);
begin
   doserror := 5
end;
{ the file path, in the current directory or one of dirlist's
  (separated by ;), or '' }
function fsearch(path: pathstr; dirlist: string): pathstr;
var
   d, r: pathstr;
   i: integer;
begin
   r := '';
   if dosexists(path) then r := path;
   while (r = '') and (dirlist <> '') do begin
      i := pos(';', dirlist);
      if i = 0 then i := length(dirlist) + 1;
      d := copy(dirlist, 1, i - 1);
      delete(dirlist, 1, i);
      if d <> '' then begin
         if (d[length(d)] <> '/') and (d[length(d)] <> '\') then
            d := d + '/';
         d := d + path;
         if dosexists(d) then r := d
      end
   end;
   fsearch := r
end;
function fexpand(path: pathstr): pathstr;
begin
   fexpand := dosfexpand(path)
end;
{ no drives here: -1, Turbo's answer for an invalid one }
function diskfree(drive: byte): longint;
{ the current drive and C: are the host's disk; how much is free is
  not known, and is said to be as much as a longint can }
begin
   if (drive = 0) or (drive = 3) then diskfree := maxlongint
   else diskfree := -1
end;
function disksize(drive: byte): longint;
begin
   disksize := diskfree(drive)
end;
{ DOS's two switches: kept, and nothing more }
procedure getcbreak(var break: boolean);
begin
   break := cbreak
end;
procedure setcbreak(break: boolean);
begin
   cbreak := break
end;
procedure getverify(var verify: boolean);
begin
   verify := verifying
end;
procedure setverify(verify: boolean);
begin
   verifying := verify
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
   cbreak := false;
   verifying := false;
   doserror := 0
end.
