* Cancel when a function's declared parameters cannot be made (more
* LOCALs than there is room for): its first line is not run
* oracle-skip: answers Cancel to an error, which the compiled program has no keys for
? r(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15)
? "never"
FUNCTION r(a, b, c, d, e, f, g, h, i, j, k, l, m, o, n)
IF n > 600
  RETURN n
ENDIF
RETURN r(a, b, c, d, e, f, g, h, i, j, k, l, m, o, n + 1)
