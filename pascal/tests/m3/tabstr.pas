program tabstr(output);
{ hand-checked: a tab in a string is itself; elsewhere it is a blank }
begin
	writeln('a	b', ord('	'):4)
end.
