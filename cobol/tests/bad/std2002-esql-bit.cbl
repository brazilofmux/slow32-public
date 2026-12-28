identification division.
program-id. p.
data division.
working-storage section.
01 b pic 1(9) usage bit.
procedure division.
    exec sql insert into t values (:b) end-exec
    stop run.
