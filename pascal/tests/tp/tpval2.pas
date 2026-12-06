program tpval2;
{ val rejects an integer past the signed range, keeps -2147483648,
  and rejects a real that overflows to infinity }
var l: longint; c: integer; r: real;
begin
   val('2147483647', l, c);
   writeln(l, ' ', c);
   val('2147483648', l, c);
   writeln(l, ' ', c);
   val('-2147483648', l, c);
   writeln(l, ' ', c);
   val('-2147483649', l, c);
   writeln(l, ' ', c);
   val('1e9999', r, c);
   writeln(r:0:1, ' ', c);
   val('$7FFFFFFF', l, c);
   writeln(l, ' ', c);
   val('$80000000', l, c);
   writeln(l, ' ', c)
end.
