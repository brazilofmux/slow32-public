*> COMMIT and ROLLBACK are users' words until 2023: paragraph-names here,
*> one of them performed.  (A paragraph COMMIT no statement names is warned
*> about: it is a statement to 2023 and to other compilers.)  No oracle.
identification division.
program-id. commitpara.
procedure division.
main-1.
    perform commit
    perform rollback thru rollback
    stop run.
commit.
    display "commit".
rollback.
    display "rollback".
