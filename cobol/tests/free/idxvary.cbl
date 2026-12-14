identification division.
program-id. idxvary.
*> Variable-length records on an indexed file (X3.23-1985 RECORD
*> clause; 2023 13.18.43): WRITE stores the length the DEPENDING ON item
*> gives, READ gives it back, REWRITE may change it, and a length
*> outside the range is status 44.  Every record came back at the full
*> length before (cobol ISSUES-147): a slot had no room for a length.
environment division.
input-output section.
file-control.
    select v assign to 'tmp/idxvary.dat'
        organization is indexed access mode is dynamic
        record key is v-key
        alternate record key is v-tag with duplicates
        file status is fs.
data division.
file section.
fd  v record is varying in size from 6 to 30 depending on v-len.
01  v-rec.
    05 v-key  pic xx.
    05 v-tag  pic xxx.
    05 v-text pic x(25).
working-storage section.
77  fs     pic xx.
77  v-len  pic 99.
procedure division.
    open output v
    move 'B1RED short' to v-rec move 11 to v-len write v-rec
    move 'A1BLUa much longer record' to v-rec move 25 to v-len write v-rec
    move 'C1RED mid size' to v-rec move 14 to v-len write v-rec
    move 'D1RED' to v-rec move 5 to v-len write v-rec
    display 'too short ' fs
    move 31 to v-len write v-rec
    display 'too long ' fs
    close v
    open i-o v
    perform show-all
    move 'B1' to v-key
    read v invalid key display 'no B1' end-read
    display 'random ' v-len ' [' v-rec(1:v-len) ']'
    move 'B1RED now rather longer' to v-rec move 23 to v-len
    rewrite v-rec
    display 'rewrite ' fs
    move 'A1' to v-key delete v
    close v
    open input v
    perform show-all
    move 'RED' to v-tag
    start v key is = v-tag
    perform until fs not = '00' and fs not = '02'
        read v next at end continue
            not at end display 'tag ' fs ' ' v-len ' [' v-rec(1:v-len) ']'
        end-read
    end-perform
    close v
    stop run.
show-all.
    move low-values to v-key
    start v key is > v-key
    perform until fs not = '00'
        read v next at end continue
            not at end display v-len ' [' v-rec(1:v-len) ']'
        end-read
    end-perform.
