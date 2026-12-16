program tpstrcut;
{ a string too long for its typed constant is cut }
const
   a: string[3] = 'abcd';
   b: array [1..2] of string[2] = ('xyz', 'q');
   c: string[1] = #65#66;
   d: string[1] = 'z';
   e: string[2] = '';
   r: record x: integer; s: string[1] end = (x: 5; s: 'long');
begin
   writeln(a, length(a), b[1], b[2], c, length(c), d);
   writeln(length(e), r.s, length(r.s), r.x)
end.
