program tpswag1;
{ what SWAG's programs needed (docs/plans/swag.md, S1): ^string,
  arrays of char as strings, FillChar of booleans and chars, typed
  string constants joined by +, a string result's characters assigned
  (F[0] := ...), f(...)^, SizeOf of a with's field, variable casts in a
  with and as var arguments, one untyped file type, $B+ }
type ps = ^string;
     hdr = record id: array [1..2] of char; n: word end;
     bytes = record lo, hi: byte end;
     rec = record name: string[20]; age: byte end;
const code64: string[30] = 'ABC' + 'DEF' + #33;
      blank: string[5] = ^G;
var p: ps; h: hdr; a: array [1..4] of boolean; r: rec; w: word;
    f: file; i: integer; s: string;
    calls: integer;
function hex(b: byte): string;
const d: array [0..15] of char = '0123456789ABCDEF';
begin
  hex[0] := #2;
  hex[1] := d[b shr 4];
  hex[2] := d[b and 15]
end;
function mk(v: string): ps;
var q: ps;
begin
  new(q); q^ := v; mk := q
end;
function opened(var x: file): boolean;
begin
  opened := true
end;
function t(b: boolean): boolean;
begin
  calls := calls + 1; t := b
end;
procedure swapb(var x, y: byte);
var z: byte;
begin
  z := x; x := y; y := z
end;
begin
  new(p); p^ := 'pointed';
  writeln(p^, ' ', mk('made')^, ' ', length(mk('xy')^));
  h.id[1] := 'M'; h.id[2] := 'Z';
  if h.id = 'MZ' then writeln('exe');
  if h.id <> 'ZM' then writeln('not zm');
  fillchar(a, sizeof(a), true); writeln(a[1], a[4]);
  fillchar(s, sizeof(s), 'x'); s[0] := #3; writeln(s);
  writeln(code64, ' ', length(code64), ' ', length(blank),
          ord(blank[1]));
  with r do writeln(sizeof(name), ' ', sizeof(age));
  writeln(hex(171), hex(5));
  w := $1234;
  with bytes(w) do writeln(lo, ' ', hi);
  swapb(bytes(w).lo, bytes(w).hi); writeln(w);
  writeln(opened(f));
  calls := 0;
  {$B+} if t(false) and t(true) then; writeln(calls);
  {$B-} calls := 0; if t(false) and t(true) then; writeln(calls)
end.
