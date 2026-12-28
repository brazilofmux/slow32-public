*> Eight file rules regression/fuzz/cobfile.py found broken (cobol
*> ISSUES-155); the status the standard gives is in parentheses.
*> No oracle: GnuCOBOL 4 has no READ PREVIOUS of a sequential file.
identification division. program-id. filemodes.
environment division. input-output section. file-control.
    select r assign to "filemodesr.dat" organization relative access dynamic relative key rk file status st.
    select rs assign to "filemodesr.dat" organization relative access sequential relative key rk1 file status st.
    select optional ro assign to "filemodesn.dat" organization relative access random relative key rk file status st.
    select q assign to "filemodesq.dat" organization sequential file status st.
    select optional xo assign to "filemodesx.dat" organization indexed access dynamic record key xk file status st.
data division. file section.
fd r record varying from 1 to 5 depending on dl. 01 r1 pic x(5).
fd rs record varying from 1 to 5 depending on dl. 01 rs1 pic x(5).
fd ro. 01 ro1 pic x(5).
fd q. 01 q1 pic x(3).
fd xo. 01 xo1. 05 xk pic x(2). 05 filler pic x(3).
working-storage section. 01 st pic xx. 01 rk pic 99. 01 rk1 pic 9. 01 dl pic 9.
procedure division.
*> a random READ needs INPUT or I-O
    open output r. move 5 to dl. move 1 to rk. move "one" to r1. write r1.
    read r invalid key continue end-read. display "read, output " st " (47)". close r.
*> READ PREVIOUS after OPEN: the first record; of an empty file, at end
    open output q. close q. open input q. read q previous at end continue end-read. display "previous, empty " st " (10)". close q.
    open output q. write q1 from "aaa". write q1 from "bbb". close q.
    open input q. read q previous. display "previous " st " " q1 " (aaa)".
    read q next. display "next " st " " q1 " (bbb)". read q previous. display "previous " st " " q1 " (aaa)". close q.
*> an OPTIONAL file that is absent
    open input ro. move 1 to rk. read ro invalid key continue end-read. display "absent, random " st " (23)". close ro.
    open input xo. read xo next at end continue end-read. display "absent, next " st " (10)". close xo.
    open input xo. read xo next at end continue end-read. display "opened again " st " (10)". close xo.
*> a refused WRITE is the last statement: no REWRITE or DELETE of the record read
    open i-o rs. read rs. write rs1 invalid key continue end-write. display "write, i-o " st " (48)".
    delete rs. display "delete " st " (43)". close rs.
*> a record number the RELATIVE KEY item cannot hold
    open i-o r. move 9 to rk. move 3 to dl. move "nin" to r1. write r1. move 10 to rk. move 4 to dl. write r1. close r.
    open extend rs. write rs1 invalid key continue end-write. display "eleventh " st " (24)". close rs.
    open input rs. read rs. read rs. display "ninth " st " " rk1 dl " (93)".
    read rs at end continue end-read. display "tenth " st " " rk1 dl " (14, still 93)". close rs.
*> EXTEND goes on after the highest record there is
    open i-o r. move 10 to rk. delete r. move 9 to rk. delete r. close r.
    open extend rs. move 2 to dl. write rs1 from "tw". display "extend " st " " rk1 " (2)". close rs.
    stop run.
