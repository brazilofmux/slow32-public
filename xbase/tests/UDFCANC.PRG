* Cancel inside a function: nothing more of the statement calling it
* oracle-skip: answers Cancel to an error, which the compiled program has no keys for
? "a", f()
? "never"
FUNCTION f
x = nosuch
RETURN 1
