' A graphics mode's pages: one drawn on, one shown; PCOPY; what SCREEN keeps
ON ERROR GOTO oops
SCREEN 7, , 1, 0
PSET (5, 5), 4: LOCATE 3, 4: COLOR 2: o$ = STR$(POINT(5, 5))
SCREEN , , 0, 0: o$ = o$ + STR$(POINT(5, 5)) + STR$(CSRLIN): PSET STEP(1, 1): o$ = o$ + STR$(POINT(6, 6))
SCREEN , , 1: o$ = o$ + STR$(POINT(5, 5)) + STR$(POINT(6, 6)) + STR$(CSRLIN) + STR$(POS(0))
PCOPY 1, 3: CLS : o$ = o$ + STR$(POINT(5, 5)): PCOPY 3, 1: o$ = o$ + STR$(POINT(5, 5))
SCREEN , , 3, 1: CLS : SCREEN , , 1, 3: o$ = o$ + STR$(POINT(5, 5)): SCREEN 7: o$ = o$ + STR$(POINT(5, 5))
PCOPY 0, 8: SCREEN , , 8, 0: SCREEN 9, , 2: SCREEN 13, , 1: SCREEN 7, , , 8: o$ = o$ + STR$(POINT(5, 5))
SCREEN 8, , 3: PSET (1, 1), 6: PCOPY 3, 0: SCREEN 8, , 0, 0: o$ = o$ + STR$(POINT(1, 1)): PCOPY 0, 4
SCREEN 9, , 1: PSET (1, 1), 6: PCOPY 1, 0: SCREEN , , 0, 0: o$ = o$ + STR$(POINT(1, 1)): PCOPY 0, 2
SCREEN 13: PCOPY 0, 0: PCOPY 0, 1
SCREEN 0: WIDTH 80
PRINT o$
SYSTEM
oops: o$ = o$ + " E" + LTRIM$(STR$(ERR)): RESUME NEXT
