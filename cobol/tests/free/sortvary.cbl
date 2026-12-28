identification division.
program-id. sortvary.
*> Records of varying length through a SORT and a MERGE (X3.23-1985 RECORD
*> clause general rules, 2023 13.18.43.4 rules 13, 15 and 16): RETURN sets
*> the DEPENDING ON item to the length of the record it returns, and the
*> length of what INTO moves; USING takes each record's own length, and
*> GIVING writes it (14.9.40.4 rules 12b, 15b).  cobol ISSUES-159.
environment division.
input-output section.
file-control.
    select srt assign to "tmp/sortvary.wrk".
    select o assign to "tmp/sortvary.wrk".
    select f assign to "tmp/sortvary.d1" organization sequential.
    select g assign to "tmp/sortvary.d2" organization sequential.
    select h assign to "tmp/sortvary.d3" organization sequential.
    select k assign to "tmp/sortvary.d4" organization sequential.
data division.
file section.
sd srt record is varying in size from 2 to 9 characters depending on v-len.
01 s-rec. 05 s-key pic x. 05 s-rest pic x(8).
sd o record is varying in size from 2 to 6 characters.
01 o-rec. 05 o-n pic 9. 05 o-t. 10 o-e pic x occurs 1 to 5 depending on o-n.
01 o-short. 05 o-m pic 9. 05 o-c pic x.
fd f record is varying in size from 2 to 9 characters depending on f-len.
01 f-rec pic x(9).
fd g record is varying in size from 2 to 9 characters depending on g-len.
01 g-rec pic x(9).
fd h record is varying in size from 2 to 9 characters depending on h-len.
01 h-rec pic x(9).
fd k.
01 k-rec pic x(9).
working-storage section.
01 v-len pic 99 value 0.
01 f-len pic 99 value 0.
01 g-len pic 99 value 0.
01 h-len pic 99 value 0.
01 tot pic 999 value 0.
01 e pic 9.
01 w.
   05 w9 pic x(9).
procedure division.
main section.
m.
    sort srt on descending key s-key input procedure is ins output procedure is outs.
*>  a file of three lengths, sorted into two others; the items hold other lengths
    open output f.
    move "czzzzzzz" to f-rec move 8 to f-len write f-rec.
    move "ay" to f-rec move 2 to f-len write f-rec.
    move "bxxx" to f-rec move 4 to f-len write f-rec.
    close f.
    move 9 to v-len g-len h-len.
    sort srt on ascending key s-key using f giving g h.
    perform show-g.
    perform show-h.
*>  a merge keeps them too; a file of fixed length is filled with spaces
    open output f.
    move "aaaaaaaaa" to f-rec move 9 to f-len write f-rec.
    move "bb" to f-rec move 2 to f-len write f-rec.
    close f.
    merge srt on ascending key s-key using f g giving h k.
    perform show-h.
    open input k. move 0 to e.
    perform until e = 1
        read k at end move 1 to e not at end display "k [" k-rec "]" end-read
    end-perform.
    close k.
*>  without DEPENDING ON the length is the record's: its occurrences, or its 01
    sort o on descending key o-n input procedure is ino giving h.
    perform show-h.
    stop run.
show-g.
    open input g. move 0 to e.
    perform until e = 1
        read g at end move 1 to e not at end display "g " g-len " [" g-rec(1:g-len) "]" end-read
    end-perform.
    close g.
show-h.
    open input h. move 0 to e.
    perform until e = 1
        read h at end move 1 to e not at end display "h " h-len " [" h-rec(1:h-len) "]" end-read
    end-perform.
    close h.
ins section.
i.
    move "a23456789" to s-rec move 9 to v-len release s-rec.
    move "b234" to s-rec move 4 to v-len release s-rec.
    move "c2" to s-rec move 2 to v-len release s-rec.
outs section.
j.
    move 0 to e v-len.
    perform until e = 1
        move all "." to w
        return srt into w at end move 1 to e
            not at end add v-len to tot
                display v-len " [" s-rec(1:v-len) "] into [" w "]"
        end-return
    end-perform.
    display "total " tot.
ino section.
p.
    move 5 to o-n move spaces to o-t.
    move 3 to o-n move "xyz" to o-t release o-rec.
    move 5 to o-n move "vwxyz" to o-t release o-rec.
    move "1q" to o-short release o-short.
