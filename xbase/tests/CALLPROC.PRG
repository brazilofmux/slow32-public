* oracle-skip: CALLS7's procedures, not a program
PROCEDURE addone
PARAMETERS p1, p2, p3
p1 = p1 + 1
p2 = "changed"
p3 = 99
RETURN
PROCEDURE priv
PRIVATE x
x = 20
? "x in priv", x
RETURN
PROCEDURE setnew
newvar = 5
RETURN
PROCEDURE chain1
y = 2
DO chain2
? "never"
RETURN
PROCEDURE chain2
y = 3
RETURN TO MASTER
PROCEDURE hide
PRIVATE v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21, v22, v23, v24, v25, v26, v27, v28, v29, v30, v31, v32, v33, v34, v35
PRIVATE v36, v37, v38, v39, v40, v41, v42, v43, v44, v45, v46, v47, v48, v49, v50, v51, v52, v53, v54, v55, v56, v57, v58, v59, v60, v61, v62, v63, v64, v65, v66, v67, v68, v69, v70
v1 = 0
v2 = 0
v3 = 0
v4 = 0
v5 = 0
v6 = 0
v7 = 0
v8 = 0
v9 = 0
v10 = 0
v11 = 0
v12 = 0
v13 = 0
v14 = 0
v15 = 0
v16 = 0
v17 = 0
v18 = 0
v19 = 0
v20 = 0
v21 = 0
v22 = 0
v23 = 0
v24 = 0
v25 = 0
v26 = 0
v27 = 0
v28 = 0
v29 = 0
v30 = 0
v31 = 0
v32 = 0
v33 = 0
v34 = 0
v35 = 0
v36 = 0
v37 = 0
v38 = 0
v39 = 0
v40 = 0
v41 = 0
v42 = 0
v43 = 0
v44 = 0
v45 = 0
v46 = 0
v47 = 0
v48 = 0
v49 = 0
v50 = 0
v51 = 0
v52 = 0
v53 = 0
v54 = 0
v55 = 0
v56 = 0
v57 = 0
v58 = 0
v59 = 0
v60 = 0
v61 = 0
v62 = 0
v63 = 0
v64 = 0
v65 = 0
v66 = 0
v67 = 0
v68 = 0
v69 = 0
v70 = 0
RETURN
PROCEDURE hideall
PRIVATE ALL LIKE v*
v1 = -1
v2 = -1
v3 = -1
v4 = -1
v5 = -1
v6 = -1
v7 = -1
v8 = -1
v9 = -1
v10 = -1
v11 = -1
v12 = -1
v13 = -1
v14 = -1
v15 = -1
v16 = -1
v17 = -1
v18 = -1
v19 = -1
v20 = -1
v21 = -1
v22 = -1
v23 = -1
v24 = -1
v25 = -1
v26 = -1
v27 = -1
v28 = -1
v29 = -1
v30 = -1
v31 = -1
v32 = -1
v33 = -1
v34 = -1
v35 = -1
v36 = -1
v37 = -1
v38 = -1
v39 = -1
v40 = -1
v41 = -1
v42 = -1
v43 = -1
v44 = -1
v45 = -1
v46 = -1
v47 = -1
v48 = -1
v49 = -1
v50 = -1
v51 = -1
v52 = -1
v53 = -1
v54 = -1
v55 = -1
v56 = -1
v57 = -1
v58 = -1
v59 = -1
v60 = -1
v61 = -1
v62 = -1
v63 = -1
v64 = -1
v65 = -1
v66 = -1
v67 = -1
v68 = -1
v69 = -1
v70 = -1
RETURN
PROCEDURE deep
PARAMETERS k
PRIVATE a, b
a = k
b = k
IF k < 400
  DO deep WITH k + 1
ELSE
  ? "deep", k
ENDIF
RETURN
FUNCTION fact
PARAMETERS n
IF n <= 1
  RETURN 1
ENDIF
RETURN n * fact(n - 1)
