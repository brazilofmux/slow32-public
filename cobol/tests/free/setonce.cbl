*> SET reads its sender once, before the first receiver (X3.23-1985 SET
*> general rules 3d and 4; 2023 14.9.39.4 rules 2 and 3), so an index that
*> subscripts the sender and is set by the statement changes nothing.  And
*> INSPECT TALLYING takes a counter that is subscripted or qualified after
*> an ALL phrase.  GnuCOBOL reads the sender again for each receiver.
identification division.
program-id. setonce.
data division.
working-storage section.
01 rn. 05 n pic 9 occurs 9 indexed by i j k.
01 rx. 05 x usage index occurs 9 indexed by p q.
01 d usage index.
01 c pic 99.
01 a pic 9 value 2.
01 g1. 05 cn pic 99 occurs 3.
01 g2. 05 cn pic 99 occurs 3.
01 src pic x(12) value "12,-7,ab,345".
procedure division.
main-1.
    move "315426789" to rn
    set i to 1
    set i j k to n (i)
    perform show-it
    set i j k up by n (i)
    perform show-it
    set i j k down by n (i - 3)
    perform show-it
    set p to 2
    set x (2) to p
    set p to 7
    set x (7) to p
    set p to 2
    set p d q to x (p + 5)
    set i to p
    set j to q
    set k to d
    perform show-it
    move zeros to g1 g2
    inspect src tallying cn of g1 (a) for all "," cn of g2 (a + 1) for all "a" "b" cn in g1 (1) for characters after "b"
    display g1 " " g2
    stop run.
show-it.
    set c to i display c " " no advancing
    set c to j display c " " no advancing
    set c to k display c.
