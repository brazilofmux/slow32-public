program gotos(output);
{ goto out of a procedure into the block that encloses it: out of nested
  calls, out of recursion, with live registers and set temporaries in
  the frames given up }
var depth: integer;

procedure search(target: integer);
label 1, 2;
var found: integer;
   procedure dive(n: integer);
   begin
      depth := depth + 1;
      if n = target then begin found := n; goto 1 end;
      if n > 20 then goto 2;
      dive(n + 3)
   end;
begin
   found := -1;
   depth := 0;
   dive(0);
   writeln('never here');
1: writeln('found ', found:1, ' at depth ', depth:1);
   goto 2;
2: if found < 0 then writeln('not found after ', depth:1)
end;

function f(x: integer): integer;
label 9;
   function g(y: integer): integer;
   begin
      if y > 5 then goto 9;
      g := y * 2
   end;
begin
   f := 0;
   f := 100 + g(x) * ord('a' in ['a', 'b']);
   9: ;
end;

begin
   search(9);
   search(10);
   writeln(f(2):1, ' ', f(7):1)
end.
