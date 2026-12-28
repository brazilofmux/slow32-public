*> SQL descriptors, values by type (cobol ISSUES-180): a decimal and a
*> national item given as character data, text past 511 bytes, and a
*> descriptor DESCRIBE counted more into than it has room for, which
*> EXECUTE USING refuses (07008).  The input and output are the rules of
*> docs/esql.md.  No oracle: GnuCOBOL has no precompiler of its own.
identification division.
program-id. esqldesc2.
data division.
working-storage section.
01 d pic s9(5)v99 value 12.5.
01 u pic n(4) value n"ab".
01 q pic x(20).
01 w pic x(600).
01 big pic s9(9) comp.
01 sqlcode pic s9(9) comp-5.
01 sqlstate pic x(5).
procedure division.
    exec sql allocate descriptor 'i' with max 2 end-exec
    exec sql prepare p from 'select ? from (select 1)' end-exec
    exec sql set descriptor 'i' count = 1 end-exec
    exec sql set descriptor 'i' value 1 type = 12, length = 20, data = :d end-exec
    exec sql allocate descriptor 'o' end-exec
    exec sql execute p into sql descriptor 'o' using sql descriptor 'i' end-exec
    exec sql get descriptor 'o' value 1 :q = data end-exec
    display "decimal as varchar [" q "] " sqlcode " " sqlstate
    exec sql set descriptor 'i' value 1 type = 12, length = 20, data = :u end-exec
    exec sql execute p into sql descriptor 'o' using sql descriptor 'i' end-exec
    exec sql get descriptor 'o' value 1 :q = data end-exec
    display "national as varchar [" q "] " sqlcode " " sqlstate
    move all "x" to w
    exec sql set descriptor 'i' value 1 type = 12, length = 600, data = :w end-exec
    exec sql prepare l from 'select length(?) from (select 1)' end-exec
    exec sql execute l into sql descriptor 'o' using sql descriptor 'i' end-exec
    exec sql get descriptor 'o' value 1 :big = data end-exec
    display "long " big " " sqlcode " " sqlstate
    exec sql prepare m from 'select ?, ?, ? from (select 1)' end-exec
    exec sql describe input m using sql descriptor 'i' end-exec
    display "describe " sqlcode " " sqlstate
    exec sql execute m into sql descriptor 'o' using sql descriptor 'i' end-exec
    display "short " sqlcode " " sqlstate
    stop run.
