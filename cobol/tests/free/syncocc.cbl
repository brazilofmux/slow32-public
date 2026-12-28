*> SYNCHRONIZED applies to each occurrence of a table (2023 13.18.55.4 rule
*> 8a): slack bytes at the end of an occurrence that needs them.  A group
*> of 7 bytes put the second N at an odd address (cobol ISSUES-170).
identification division.
program-id. syncocc.
data division.
working-storage section.
01 a.
  05 p pic x.
  05 t occurs 3.
    10 c pic x.
    10 n pic s9(9) comp sync.
01 b.
  05 u occurs 2.
    10 v occurs 2.
      15 m pic s9(4) comp sync.
      15 d pic x.
    10 w pic s9(9) comp sync.
    10 e pic x.
01 r.
  05 q pic x.
  05 g.
    10 n2 pic s9(9) comp sync.
    10 c2 pic x.
procedure division.
  display function length(a) " " function length(t(1)) " " function length(b) " " function length(u(1)) " " function length(v(1 1)) " " function length(r)
  move all "." to a move zero to n(1) n(2) n(3)
  inspect a replacing all x"00" by "0" display a
  stop run.
