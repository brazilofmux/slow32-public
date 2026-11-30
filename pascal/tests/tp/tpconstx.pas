program tpconstx;
{ Turbo's constant expressions: strings, characters and chr joined by
  +, reals worked at compile time, set constants }
const
  ver = '2.1';
  esc = #27;
  hdr = #27 + '[';
  cls = esc + '[2J';
  title = 'Prog ' + ver + ' - ' + chr(42) + ' done';
  two = 'ab' + 'c' + chr(65) + ^M;
  tixsec = 18.2;
  tixmin = tixsec * 60.0;
  half = 1 / 2;
  big = 3 * 1000 + 7;
  neg = -tixsec + 2;
  digits = ['0'..'9'];
  ops = ['+', '-', '*', '/'];
  none = [];
  small = [1, 3, 5..7];
  ch = 'x';
  chs = ch + ch;
var s: string; c: char; i: integer;
begin
  writeln(title, ' ', length(title));
  s := hdr; writeln(length(s), ord(s[1]));
  s := cls; writeln(length(s), s[2], s[3], s[4]);
  writeln(two, '|', length(two));
  writeln(tixmin:0:4, ' ', half:0:3, ' ', big, ' ', neg:0:2);
  writeln(tixmin * 2:0:2, ' ', -tixmin:0:1);
  for c := ' ' to '~' do if c in digits + ops then write(c);
  writeln;
  for i := 0 to 9 do if i in small then write(i);
  writeln;
  writeln(chs, length(chs));
end.
