program bpopenst;
{ BP 7's OpenString: a var parameter taking strings of any declared
  length, a const one taking any string }
var a: string[5]; b: string[20]; c: string;
procedure fill(var s: openstring; ch: char);
begin
  s := ch + ch + ch
end;
function len(const s: openstring): integer;
begin
  len := length(s)
end;
begin
  fill(a, 'x'); fill(b, 'y'); fill(c, 'z');
  writeln(a, b, c, ' ', len(a), len('hello'))
end.
