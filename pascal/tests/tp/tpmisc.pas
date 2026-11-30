program tpmisc;
{ Turbo: #13 and 'a'#33'b' strings, case ... else, declarations in
  any order, exit, upcase, frac, int, pi, random (TP 5.5's generator,
  seeded), halt with a status }
const greeting = 'Hi'#33#$21' there'#9'tab';
      bell = #7;
      crlf: array [1..2] of char = #13#10;
var i: integer;
function first_big(lim: integer): integer;
var k: integer;
const primes: array [1..5] of integer = (2, 3, 5, 7, 11);
begin
   first_big := -1;
   for k := 1 to 5 do
      if primes[k] > lim then begin
         first_big := primes[k];
         exit
      end
end;
var j: integer;
procedure later;
begin
   writeln('later ', j)
end;
const after = 'declared after a routine';
begin
   writeln(greeting, ' ', ord(bell), ' ', ord(crlf[1]), ord(crlf[2]));
   writeln(first_big(4), ' ', first_big(20), ' ', after);
   for i := 0 to 5 do
      case i of
         1: write('one ');
         2, 3: write('two-three ')
      else
         write('other ', i, ' ')
      end;
   writeln;
   case 7 of 1: writeln('no'); else writeln('else'); end;
   j := 5;
   later;
   writeln(frac(3.75):0:2, ' ', int(-3.75):0:1, ' ', pi:0:9, ' ',
           frac(-2.5):0:2, ' ', int(7):0:1);
   RandSeed := 42;
   for i := 1 to 5 do write(random(100), ' ');
   writeln(random:0:6, ' ', RandSeed);
   writeln(upcase('q'), upcase('Q'), upcase('5'), upcase('{'));
   if i > 100 then exit;
   writeln('halting');
   halt(7);
   writeln('not reached')
end.
