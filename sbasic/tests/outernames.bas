' numeric FUNCTIONs and SUBs that use the main program's CONSTs, what it
' shares, and FUNCTIONs of no parameters: none is a variable of their own
DECLARE FUNCTION three ()
CONST five = 5
DIM SHARED k, w AS INTEGER, i, x
k = 2: w = 4: x = 9
PRINT usesc(2); usesk(2); usesw(3); w; uses3(2)
PRINT counts(2); i; hides(2); x; power(3)
FUNCTION usesc (a)
    usesc = a * five
END FUNCTION
FUNCTION usesk (a)
    usesk = a * k: k = k + 1
END FUNCTION
FUNCTION usesw (a)
    usesw = a * w: w = w + 1
END FUNCTION
FUNCTION uses3 (a)
    uses3 = a * three
END FUNCTION
FUNCTION three
    three = 3
END FUNCTION
FUNCTION counts (a)
    FOR i = 1 TO 3: counts = i * a: NEXT
END FUNCTION
FUNCTION hides (x)
    hides = x * 2: x = 1
END FUNCTION
FUNCTION power (n)
    IF n > 0 THEN power = k * power(n - 1) ELSE power = 1
END FUNCTION
