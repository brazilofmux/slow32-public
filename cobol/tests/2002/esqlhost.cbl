*> SQL host variables (cobol ISSUES-177).  A number with decimals is a number
*> to SQLite, so a comparison with an expression is right; items of more
*> than 18 digits, scaled (P) ones and numeric-edited ones; national items
*> go as UTF-8; an empty string fills a national item with its own spaces; a
*> text that only starts with digits is no number; a positioned UPDATE needs
*> its cursor on a row; a cursor opened 600 times is closed by COMMIT.
*> No oracle: GnuCOBOL has no precompiler of its own.
identification division.
program-id. esqlhost.
data division.
working-storage section.
01 lim pic 9(5)v99 value 10.50.
01 lim2 pic 9(5)v99 value 9.50.
01 n pic s9(9).
01 big pic 9(25) value 1234567890120000000000000.
01 bigo pic 9(25) value 0.
01 ed pic zz9.99.
01 nat pic n(4) value n"né".
01 nato pic n(4) value n"zz".
01 p pic 9(3)ppp value 123000.
01 po pic 9(3)ppp value 0.
01 v9 pic vpp99 value .0012.
01 sqlcode pic s9(9) comp-5.
01 sqlstate pic x(5).
procedure division.
main-1.
    exec sql create table t (k integer, a decimal(9,2), s varchar(20)) end-exec
    exec sql insert into t values (1, 6.00, '12ab') end-exec
    exec sql insert into t values (2, 4.00, '') end-exec
    exec sql select count(*) into :n from t where a * 2 > :lim end-exec
    display "expression over a limit " n " " sqlstate
    exec sql select count(*) into :n from t where :lim2 < :lim end-exec
    display "9.50 below 10.50 " n " " sqlstate
    exec sql select :big into :bigo from t where k = 1 end-exec
    display "25 digits " bigo " " sqlstate
    exec sql select a into :ed from t where k = 1 end-exec
    display "edited [" ed "] " sqlstate
    exec sql select :nat, length(:nat) into :nato, :n from t where k = 1 end-exec
    display "national [" nato "] " n " " sqlstate
    exec sql select s into :nato from t where k = 2 end-exec
    display "national, empty [" nato "] " sqlstate
    exec sql select :p, :v9 * 10000 into :po, :n from t where k = 1 end-exec
    display "scaled " po " " n " " sqlstate
    exec sql select s into :n from t where k = 1 end-exec
    display "12ab as a number " n " " sqlstate
    exec sql declare c cursor for select k from t order by k end-exec
    exec sql open c end-exec
    exec sql fetch c into :n end-exec
    exec sql close c end-exec
    exec sql open c end-exec
    exec sql update t set a = 0 where current of c end-exec
    display "UPDATE before a FETCH " sqlcode " " sqlstate
    perform 3 times exec sql fetch c into :n end-exec end-perform
    exec sql delete from t where current of c end-exec
    display "DELETE past the end " sqlcode " " sqlstate
    exec sql close c end-exec
    exec sql select count(*) into :n from t where a > 0 end-exec
    display "rows untouched " n
    perform 600 times
        exec sql open c end-exec
        exec sql close c end-exec
    end-perform
    exec sql open c end-exec
    exec sql commit end-exec
    exec sql fetch c into :n end-exec
    display "FETCH after COMMIT " sqlcode " " sqlstate
    stop run.
