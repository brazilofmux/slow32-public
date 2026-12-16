program tpstrfn;
{ a function given eight strings made for it: more than 2 KB of
  temporaries are dropped after the call, and the result is kept }
type
   s9 = string[9];
   fn = function(a, b, c, d, e, f, g, h, i: s9): integer;
var
   s: s9;
   v: fn;
{$F+}
function count(a, b, c, d, e, f, g, h, i: s9): integer;
begin
   count := length(a) + length(b) + length(c) + length(d) + length(e) +
            length(f) + length(g) + length(h) + length(i)
end;
function same(a, b, c, d, e, f, g, h, i: s9): real;
begin
   same := length(a) + ord(b = i) / 2
end;
{$F-}
begin
   s := 'x';
   writeln(count(s + 'a', s + 'b', s + 'c', s + 'd', s + 'e', s + 'f',
                 s + 'g', s + 'h', s + 'ij'));
   writeln(same(s + 'a', s + 'b', s + 'c', s + 'd', s + 'e', s + 'f',
                s + 'g', s + 'h', s + 'b'):1:2);
   v := count;
   writeln(v(s + 'a', s + 'b', s + 'c', s + 'd', s + 'e', s + 'f',
             s + 'g', s + 'h', s + 'ij'))
end.
