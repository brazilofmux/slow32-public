program tpstr2;
{ Turbo's strings in records and arrays, typed constants, string
  functions (recursive, exit), var strings under $V-, char and
  literal arguments, temporaries in loops and conditions }
{$V-}
type name = string[10];
     person = record first: name; age: byte; last: string[12] end;
const title: string[20] = 'Dr.';
      blank: string[3] = '';
var p: person; list: array [1..4] of name; i, j: integer; t: name;
    s: string; short: string[4];
function rev(x: string): string;
var r: string; k: integer;
begin
  r := '';
  for k := length(x) downto 1 do r := r + x[k];
  rev := r
end;
function fact(n: integer): string;
var t: string;
begin
  if n <= 1 then begin fact := '1'; exit end;
  str(n, t);
  fact := t + '*' + fact(n - 1)
end;
procedure pad(var x: string; n: integer);
begin
  while length(x) < n do x := x + '.'
end;
function same(a, b: string): boolean; begin same := a = b end;
begin
  p.first := 'Ada'; p.age := 36; p.last := 'Lovelace-Byron-King';
  writeln(p.first, ' ', p.last, ' ', p.age, ' ', length(p.last), ' ',
      sizeof(p));
  list[1] := 'pear'; list[2] := 'apple'; list[3] := 'fig';
      list[4] := 'banana';
  for i := 1 to 3 do
    for j := i + 1 to 4 do
      if list[j] < list[i] then begin t := list[i];
      list[i] := list[j]; list[j] := t end;
  for i := 1 to 4 do write(list[i], ' '); writeln;
  writeln(title, '|', blank, '|', length(blank), ' ', title + ' Who');
  writeln(rev('stressed'), ' ', rev(rev('abc')), ' ', fact(5));
  s := 'ab'; pad(s, 6); writeln(s); short := 'xy'; pad(short, 9);
      writeln(short, ' ', length(short));
  writeln(same('a', 'a'), ' ', same('a', 'b'), ' ', same('', ''),
      ' ', same('q', 'q'));
  writeln(pos('', ''), ' ', pos('a', ''), ' ', copy('', 1, 5), '|',
      length(copy('abc', 2, 0)));
  for i := 1 to 3 do begin s := copy('abcdef', i,
      2) + rev(copy('abcdef', i, 2)); write(s, ' ') end;
  writeln;
  s := 'hello';
  if s[1] = 'h' then writeln('h first');
  while length(s) > 2 do delete(s, 1, 1); writeln(s);
  case s[1] of 'l': writeln('ell'); else writeln('no') end;
  s := 'a' + 'b' + #67 + 'd'; writeln(s, ' ', s = 'abCd', ' ',
      'abCd' = s);
  writeln('abc':6, '|', 'x':3, '|', s:2, '|', s:7, '|');
  s := concat(rev('olleh'), ' ', fact(3)); writeln(s);
  str(-123456789, s); writeln(s, ' ', length(s));
  str(12.5:0:3, s); writeln(s);
  val('  -42', i, j); writeln(i, ' ', j); val('4 2', i, j);
      writeln(i, ' ', j);
  val('$1F', i, j); writeln(i, ' ', j);
  s := ''; for i := 1 to 10 do s := s + chr(ord('0') + i mod 10);
      writeln(s);
  insert('---', s, 0); writeln(s); insert('+', s, 100); writeln(s);
  delete(s, 0, 3); writeln(s); delete(s, 2, 0); writeln(s)
end.
