program control(output);
{ every statement: if, while, repeat, for both ways, case, goto,
  compound }
label 1, 2, 9999, 0004;
const ten = 10; neg = -3; letter = 'q';
type int = integer;
var i, n: int; c: char;

procedure classify(v: integer);
begin
   case v of
      1: write('one ');
      2, 3: write('two-three ');
      neg: write('neg ');
      ten: write('ten ');
      -100, 100: write('hundred ')
   end
end;

procedure forward1(n: integer); forward;
procedure forward2(n: integer);
begin
   write('f2:', n:1, ' ');
   if n > 0 then forward1(n - 1)
end;
procedure forward1;
begin
   write('f1:', n:1, ' ');
   if n > 0 then forward2(n - 1)
end;

begin
   i := 0;
   while i < 5 do i := i + 1;
   writeln(i:1);
   repeat i := i - 2 until i < 0;
   writeln(i:1);
   for i := 3 downto -2 do write(i:3);
   writeln;
   for i := 5 to 4 do write('never');
   for i := maxint - 2 to maxint do write(i - maxint:3);
   writeln;
   n := 0;
   for i := 1 to 10 do
      if odd(i) then n := n + i
      else if i mod 4 = 0 then n := n - i
      else begin n := n * 2; n := n + 1 end;
   writeln(n:1);
   classify(1); classify(3); classify(-3);
   classify(10); classify(100); classify(-100);
   writeln;
   c := letter;
   case c of 'a': writeln('a'); 'q', 'r': writeln('q or r'); end;
   i := 0;
1: i := i + 1;
   if i < 5 then goto 1;
   writeln(i:1);
   goto 2;
   writeln('skipped');
2: forward1(4);
   writeln;
   goto 0004;
   writeln('skipped');
4: writeln('label 4');
   goto 9999;
9999:
end.
