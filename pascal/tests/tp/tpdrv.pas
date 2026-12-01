{$F+}
program tpdrv;
{ TP's file records (docs/plans/swag.md, S5): text-file device drivers,
  one writing into a string, one reading lines out of one; Mode,
  RecSize and Name as the run-time keeps them; a text file read as an
  untyped one for a while by writing its Mode and RecSize }
uses dos;
type rec = record a, b: integer; c: char end;
var out, src: string; t, u, d: text; f: file of rec; g: file;
    s: string; n, i: integer; got: word; blk: array [1..4] of char;
    calls: integer;
function nothing(var f: textrec): integer;
begin
  nothing := 0
end;
function collect(var f: textrec): integer;
var i: integer;
begin
  calls := calls + 1;
  with f do begin
    for i := 0 to bufpos - 1 do out := out + upcase(bufptr^[i]);
    bufpos := 0
  end;
  collect := 0
end;
function give(var f: textrec): integer;
var i: integer;
begin
  with f do begin
    i := 0;
    while (i < length(src)) and (i < bufsize) do begin
      bufptr^[i] := src[i + 1];
      i := i + 1
    end;
    delete(src, 1, i);
    bufpos := 0;
    bufend := i
  end;
  give := 0
end;
{ a text file read as an untyped one for a moment, as SWAG's do it:
  its Mode and RecSize written, then put back }
procedure peek4(var t: text);
var bf: file absolute t;
    bfr: filerec absolute bf;
    oldmode, oldsize: word;
begin
  oldmode := bfr.mode; oldsize := bfr.recsize;
  bfr.mode := fminout;
  bfr.recsize := 1;
  blockread(bf, blk, 4, got);
  bfr.mode := oldmode;
  bfr.recsize := oldsize;
  textrec(t).bufpos := textrec(t).bufend
end;

procedure assigndev(var t: text; output: boolean);
begin
  with textrec(t) do begin
    mode := fmclosed;
    bufsize := sizeof(buffer);
    bufptr := @buffer;
    bufpos := 0;
    bufend := 0;
    openfunc := @nothing;
    if output then begin
      inoutfunc := @collect;
      flushfunc := @collect
    end else begin
      inoutfunc := @give;
      flushfunc := @nothing
    end;
    closefunc := @nothing;
    name[0] := #0
  end
end;
begin
  out := ''; calls := 0;
  assigndev(t, true);
  rewrite(t);
  write(t, 'hello, ');
  writeln(t, 'device ', 42);
  writeln(textrec(t).mode = fmoutput, ' ', length(out), ' ', calls);
  close(t);
  { the driver had TP's CR LF line ends (the length above counts them);
    shown without the CRs }
  for i := 1 to length(out) do
    if out[i] <> #13 then write(out[i]);
  writeln(textrec(t).mode = fmclosed);
  src := 'first line'#13#10'12345'#13#10'last';
  assigndev(u, false);
  reset(u);
  readln(u, s); writeln('[', s, ']');
  readln(u, n); writeln(n + 1);
  readln(u, s); writeln('[', s, '] ', eof(u));
  close(u);
  assign(f, 'tpdrv.dat'); rewrite(f);
  writeln(filerec(f).recsize, ' ', filerec(f).mode = fminout, ' ',
          filerec(f).name[0], filerec(f).name[4]);
  close(f);
  writeln(filerec(f).mode = fmclosed);
  assign(d, 'tpdrv.txt'); rewrite(d);
  writeln(d, 'abcd'); writeln(d, 'efgh'); writeln(d, 'ijkl');
  close(d);
  reset(d);
  { before any read: TP's buffer is empty, so its position and p7's
    agree }
  peek4(d);
  writeln(got, ' ', blk[1], blk[2], blk[3], blk[4]);
  readln(d, s); writeln('[', s, '] ', textrec(d).mode = fminput);
  readln(d, s); writeln('[', s, ']');
  close(d); erase(d);
  assign(g, 'tpdrv.dat'); reset(g, 7); writeln(filerec(g).recsize);
  close(g); erase(g)
end.
