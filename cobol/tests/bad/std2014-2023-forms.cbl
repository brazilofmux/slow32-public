identification division.
program-id. forms2023.
*> COBOL 2023's additions taken from -std=2002 until the ruling of
*> 2026-12-14 that they are -std=2023's: the exception-checking
*> PERFORM, PERFORM UNTIL EXIT, the B-SHIFT operators, EC-I-O-WARNING
*> and >>DISPLAY (std2014-ec-io-warning, std2014-display-dir: a
*> directive's error ends the compile).  Each refused under -std=2014.
data division.
working-storage section.
01 n pic 9 value 0.
01 a pic 1(4) value b"1010" usage bit.
01 c pic 1(4) usage bit.
procedure division.
    perform until exit
        exit perform
    end-perform.
    perform
        add 1 to n
    when exception ec-size
        continue
    end-perform.
    compute c = a b-shift-l 1.
    stop run.
