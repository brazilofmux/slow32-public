program bools(output);
{ booleans and chars, relations, not/and/or }
var p, q: boolean; c, d: char; i: integer;
begin
   for i := 0 to 3 do begin
      p := odd(i); q := i >= 2;
      writeln(ord(p):1, ord(q):2, ord(p and q):2, ord(p or q):2,
              ord(not p):2, ord(p = q):2, ord(p <> q):2, ord(p < q):2,
              ord(p <= q):2, ord(p > q):2, ord(p >= q):2)
   end;
   c := 'a'; d := 'z';
   writeln(ord(c < d):1, ord(c = 'a'):2, ord(succ(c) = 'b'):2,
           chr(ord(c) + 1), pred(d), c:3);
   writeln(ord(false):1, ord(true):2, ord(succ(false)):2,
           ord(pred(true)):2);
   if (c >= 'a') and (c <= 'z') then writeln('lower')
   else writeln('not lower');
   if not ((1 < 2) and (2 < 1)) then writeln('folded ok')
end.
