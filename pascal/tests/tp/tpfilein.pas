{ files in local and heap records, assigned 600 times }
type r = record k: integer; f: array[1..2] of text end; pr = ^r;
var i: integer; p: pr; s: string;
procedure q;
var x: r;
begin
   assign(x.f[2], 'z.tmp'); rewrite(x.f[2]); writeln(x.f[2], i);
   close(x.f[2]); reset(x.f[2]); readln(x.f[2], s); close(x.f[2])
end;
procedure dirty;
var a: array [1..900] of integer; i: integer;
begin
   for i := 1 to 900 do a[i] := 7777
end;
begin
   for i := 1 to 600 do begin
      q; dirty; new(p); assign(p^.f[1], 'z.tmp'); append(p^.f[1]);
      writeln(p^.f[1], 'more'); close(p^.f[1]); dispose(p)
   end;
   q; writeln(s);
   assign(output, ''); rewrite(output); writeln('done')
end.
