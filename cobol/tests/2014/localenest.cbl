*> Locale functions of locale functions, and notes left over (cobol
*> ISSUES-182): LOCALE-COMPARE and STANDARD-COMPARE of results of their own
*> kind and of run-time length; a function outside its rules where
*> EC-ARGUMENT-FUNCTION is not checked says nothing of a later one where it
*> is; level 0 is no level of the table; and this test's .env names no locale
*> there is, so LOCALE-DATE and LOCALE-TIME need one that is missing, saved
*> and restored or not.  No oracle: GnuCOBOL's locale is a string, and it has no STANDARD-COMPARE.
identification division.
program-id. localenest.
environment division.
configuration section.
special-names.
    locale swedish is "sv_SE.UTF-8".
data division.
working-storage section.
01 x pic x(10) value "abc".
01 n pic n(10) value n"abc".
01 lev pic 9 value 0.
01 sq pic s9(4)v99.
01 p usage pointer.
01 r pic x(20).
procedure division.
declaratives.
d1 section.
    use after exception condition ec-argument-function ec-locale-missing
        ec-order-not-supported.
d1p.
    display "condition " function trim (function exception-status).
    resume at next statement.
end declaratives.
main-s section.
main-1.
    display "trim " function locale-compare (function trim (x) "abc")
        function locale-compare ("abc" function trim (n))
        function standard-compare (function trim (x) function trim (n) 4)
    display "nested " function locale-compare (function locale-compare ("a" "b")
        function locale-compare ("b" "a"))
        function standard-compare ("a" function lower-case (function standard-compare ("a" "A" 3)) 1)
    display "two " function locale-compare ("a" "b") function locale-compare ("b" "a")
    display "[" function locale-date ("20240100") "]"
    compute sq = function sqrt (-1)
    >>turn ec-argument-function checking on
    compute sq = function sqrt (4)
    display "sqrt " sq
    move function locale-date ("20240131" swedish) to r
    display r
    move function locale-date ("20240100" swedish) to r
    display "next"
    >>turn ec-order-not-supported checking on
    move function standard-compare ("a" "b" lev) to r
    display "next"
    set p to locale lc_all
    display "not checked " function locale-time ("134512")
    >>turn ec-locale-missing checking on
    move function locale-compare ("z" "a" swedish) to r
    display "named " r
    move function locale-time ("134512") to r
    display "next"
    set locale lc_all to swedish
    move function locale-date ("20240131") to r
    display "set " r
    set locale lc_all to p
    move function locale-date ("20240131") to r
    display "next"
    stop run.
