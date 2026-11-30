program bpbasic;
{ Borland Pascal 7's additions, held to FPC -Mtp: break and continue in
  for, repeat and while; Include, Exclude; High and Low; const and open
  array parameters; inherited; private; a function called for its
  effect }
type colour = (red, green, blue);
     cset = set of colour;
     TBase = object
       n: integer;
       constructor Init(x: integer);
       function Show: integer; virtual;
     private
       secret: integer;
     end;
     TKid = object(TBase)
       constructor Init(x: integer);
       function Show: integer; virtual;
     end;
var a: array [1..5] of integer; b: array [0..2] of integer; i,
      j: integer;
    s: cset; k: TKid; w: word; c: char;
constructor TBase.Init(x: integer); begin n := x; secret := 7 end;
function TBase.Show: integer; begin writeln('base ', n); Show := n end;
constructor TKid.Init(x: integer); begin inherited Init(x * 10) end;
function TKid.Show: integer; begin write('kid: ');
      Show := inherited Show + 1 end;
function sum(const v: array of integer): longint;
var t: longint; q: integer;
begin t := 0; for q := Low(v) to High(v) do t := t + v[q]; sum := t end;
procedure fill(var v: array of integer; x: integer);
var q: integer; begin for q := 0 to High(v) do v[q] := x + q end;
function count(const s: string): integer; begin count := length(s) end;
begin
  fill(a, 10); fill(b, 100);
  writeln(sum(a), ' ', sum(b), ' ', High(a), ' ', Low(a), ' ', High(b));
  for i := 1 to 10 do begin
    if i = 3 then continue;
    if i = 7 then break;
    write(i, ' ')
  end; writeln;
  i := 0;
  repeat inc(i); if odd(i) then continue; write(i, ' ');
      until i >= 8; writeln;
  i := 0; while true do begin inc(i); if i > 4 then break end;
      writeln(i);
  s := [red]; include(s, blue); exclude(s, red); writeln(red in s,
      ' ', blue in s);
  writeln(High(integer), ' ', Low(integer), ' ', High(byte), ' ',
      Ord(High(colour)), ' ', High(char) = #255);
  writeln(count('hello'));
  k.Init(4); k.Show; writeln(k.n);
  j := k.Show;
  sum(a);
  writeln('done')
end.
