* A macro names no LOCAL (Clipper 5.2: "you cannot refer to local
* variables within macro variables and expressions"): &name reads and
* sets the PRIVATE or PUBLIC of the name, made if there is none
v = "public one"
LOCAL v := "local one", n := 5
m = "v"
? &m, v, TYPE("v"), VALTYPE(v)
&m = "set by macro"
? v, M->v
&m := v + "!"
? v, M->v
m = "n"
? TYPE("&m"), VALTYPE(n)
