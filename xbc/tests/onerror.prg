* ON ERROR, ERROR() and MESSAGE() in a compiled program: dBASE III's
* command and functions, which Clipper 5.2 left to ERRORBLOCK(), kept
* with dBASE's numbers and words
ON ERROR DO handler
? 1 + "a"
? "after", ERROR(), MESSAGE()
USE nofile
? "after", ERROR(), MESSAGE()
ON ERROR
PROCEDURE handler
? "handler", ERROR(), MESSAGE()
RETURN
