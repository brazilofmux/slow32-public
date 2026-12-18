* Cancel inside a function: nothing more of the statement calling it,
* and nothing of the line it was in (the line in error is not written)
* oracle-skip: answers Cancel to an error, which the compiled program has no keys for
? "a", f()
? "never"
FUNCTION f
x = nosuch
RETURN 1
