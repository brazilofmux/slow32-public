program tptyped;
{ Turbo's typed constants: static variables with a first value, kept
  from call to call in a routine; arrays, records, sets, strings of
  char, reals, enumerations, nil }
type colour = (red, green, blue);
     point = record x, y: integer; tag: char end;
     link = ^point;
const primes: array [1..5] of byte = (2, 3, 5, 7, 11);
      origin: point = (x: 10; y: -20; tag: 'o');
      grid: array [1..2, 1..3] of integer = ((1, 2, 3), (4, 5, 6));
      vowels: set of char = ['a', 'e', 'i', 'o', 'u'];
      digits: set of 0..15 = [0..9, 15];
      name: array [1..5] of char = 'Turbo';
      ratio: real = 2.5;
      hue: colour = green;
      count: word = 65000;
      nothing: link = nil;
      big: longint = -100000;
var i: integer;
procedure counter;
const calls: integer = 0;
begin
   inc(calls);
   write(calls, ' ')
end;
begin
   for i := 1 to 4 do counter;
   writeln;
   writeln(primes[1] + primes[5], ' ', origin.x, ' ', origin.y, ' ',
           origin.tag, ' ', sizeof(origin), ' ', sizeof(primes));
   writeln(grid[1, 3] * grid[2, 1], ' ', 'e' in vowels, ' ',
           'z' in vowels, ' ', 15 in digits, ' ', 12 in digits);
   for i := 1 to 5 do write(name[i]);
   writeln(' ', ratio:0:2, ' ', ord(hue), ' ', count + 1, ' ', big);
   writeln(nothing = nil);
   origin.x := 99;
   primes[2] := 30;
   writeln(origin.x, ' ', primes[2])
end.
