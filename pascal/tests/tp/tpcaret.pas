program tpcaret;
{ Turbo's ^X control characters: in constants, strings joined with
  ' and #, sets and case labels; after an identifier ^ dereferences,
  and ^T in a type is a pointer to T.  Case ranges, overlapping (the
  first match taken) }
type pc = ^c;
     c = record v: integer end;
     ptrt = ^T;
     t = char;
const z: char = ^Z;
      bell = ^G;
      crlf = ^M^J;
      mix = 'ab'^I'cd'#33^[;
var p: pc; q: ptrt; s: string; ch: char; a: array [1..3] of char;
begin
  new(p); p^.v := 7; new(q); q^ := 'x';
  s := ^A + ^b + ^_ + ^@;
  writeln(ord(s[1]), ord(s[2]), ord(s[3]), ord(s[4]));
  s := crlf;
  write(ord(z), ' ', ord(bell), ' ', length(s), ' ', ord(s[1]));
  s := mix;
  writeln(' ', length(s), ' ', ord(s[3]), ' ', ord(s[7]));
  writeln(p^.v, q^);
  ch := ^C;
  if ch in [#27, ^C] then writeln('in');
  case ch of
    ^A..^D: writeln('ctl');
    ^C: writeln('not reached');
    ^Z..^A: writeln('empty');
    'a'..'z', 'A'..'Z': writeln('letter')
  end;
  a[1] := 'k'; a[2] := ^H; writeln(ord(a[2]));
end.
