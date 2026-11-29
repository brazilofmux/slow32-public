(* ISO 6.1.8: a comment opened by either opener closes at either closer.
   hand-checked: FPC 3.2.2 waits for the matching closer and prints 4 *)
program comments(output);
var i: integer;
begin
   i := 1; { brace comment }
   i := i + 1; (* paren comment *)
   i := i + 1; {mixed*)
   i := i + 1; (*mixed}
   i := i + 1; (* stars ** inside *)
   writeln(i:1)
end.
