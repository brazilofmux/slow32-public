{$F+}
program tpswag3;
{ what SWAG's second round needed (docs/plans/swag.md): char arrays of
  any bounds as strings; a joined constant cut at 255; variable casts
  to a smaller type; a descendant's pointer for an ancestor's; char
  redeclared after use; a string's character as a var argument; TypeOf
  of an object with only a constructor; HeapError, RandSeed and
  InOutRes }
const c = 'abcdefghijabcdefghijabcdefghijabcdefghijabcdefghij' +
          'abcdefghijabcdefghijabcdefghijabcdefghijabcdefghij' +
          'abcdefghijabcdefghijabcdefghijabcdefghijabcdefghij' +
          'abcdefghijabcdefghijabcdefghijabcdefghijabcdefghij' +
          'abcdefghijabcdefghijabcdefghijabcdefghijabcdefghij' +
          'abcdefghijabcdefghijabcdefghij';
type np = ^nv;
     nv = object v: integer; constructor init; end;
     dp = ^dv;
     dv = object(nv) r: real; constructor init2(a: real); end;
     lst = object procedure add(p: np); end;
     big = array [1..60000] of byte;
constructor nv.init; begin v := 1 end;
constructor dv.init2(a: real); begin v := 2; r := a end;
procedure lst.add(p: np); begin write(p^.v, ' ') end;
var z: array [0..5] of char; m: array [$73..$75] of char; s: string;
    l: longint; i, n, calls: integer; ls: lst; q: np; o: nv;
    bp: ^big;
procedure flip(var ch: char);
begin
  if ch = 'a' then ch := 'A'
end;
procedure redecl;
var x: char;
    char: array [1..3] of byte;
begin
  x := 'q'; char[1] := 5; writeln(x, char[1])
end;
function hf(size: word): integer;
begin
  calls := calls + 1;
  hf := 1
end;
begin
  z := 'abcdef'; writeln(z, ' ', length(z), ' ', z[0], z[5]);
  m[$73] := 'x'; m[$74] := 'y'; m[$75] := 'z';
  s := 'got ' + m; writeln(s, ' ', m = 'xyz', ' ', length(m));
  s := c; writeln(length(s), ' ', s[255]);
  l := $10000; word(l) := 5; writeln(l);
  i := 0; byte(i) := 7; writeln(i);
  q := new(dp, init2(1.0)); ls.add(q); ls.add(new(dp, init2(2.5)));
  writeln;
  s := 'abc'; flip(s[1]); writeln(s);
  redecl;
  o.init; writeln(typeof(o) = typeof(nv), ' ', typeof(nv) = typeof(dv));
  heaperror := @hf; calls := 0; n := 0;
  repeat
    new(bp);
    if bp <> nil then n := n + 1
  until (bp = nil) or (n > 5000);
  writeln('nil: ', bp = nil, ' ', calls);
  randseed := 42; writeln(random(1000));
  inoutres := 0; writeln(ioresult)
end.
