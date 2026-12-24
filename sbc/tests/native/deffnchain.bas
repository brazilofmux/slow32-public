' Each DEF FN calls the one before twice: 2^14 calls of the first.  s32-bc,
' which inlines them, refuses it past 1,024; s32-sbc and the interpreter run it.
DEF FNA (X) = X + 1
DEF FNB (X) = FNA(X) + FNA(X)
DEF FNC (X) = FNB(X) + FNB(X)
DEF FND (X) = FNC(X) + FNC(X)
DEF FNE (X) = FND(X) + FND(X)
DEF FNF (X) = FNE(X) + FNE(X)
DEF FNG (X) = FNF(X) + FNF(X)
DEF FNH (X) = FNG(X) + FNG(X)
DEF FNI (X) = FNH(X) + FNH(X)
DEF FNJ (X) = FNI(X) + FNI(X)
DEF FNK (X) = FNJ(X) + FNJ(X)
DEF FNL (X) = FNK(X) + FNK(X)
DEF FNM (X) = FNL(X) + FNL(X)
DEF FNN (X) = FNM(X) + FNM(X)
DEF FNO (X) = FNN(X) + FNN(X)
PRINT FNO(1)
