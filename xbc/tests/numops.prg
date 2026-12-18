* Chapter 5's defects that compiled programs shared: a power of powers,
* SQRT() of a large number, the empty string found nowhere, and STR()
* rounding an exact half (away from zero, Clipper's)
? 2 ^ 3 ^ 2, 2 ** 2 ** 3
? SQRT(1E18), SQRT(1E30), SQRT(2)
? "" $ "abc", AT("", "abc"), "b" $ "abc", AT("c", "abc")
? STR(0.125, 5, 2), STR(1.005, 5, 2), STR(2.5, 3, 0), STR(-2.5, 3, 0)
