#ifndef MEMVAR_H
#define MEMVAR_H

#include "expr.h"

/* PRIVATEs and PUBLICs at once: dBASE III's 256, Clipper 5.2's 2,048
 * (memvar_max) */
#define MEMVAR_MAX     2048
#define MEMVAR_MAX_DBASE 256
/* Slots past MEMVAR_MAX that only an error handler running takes: the
 * default handler's parameter has a slot when a program has filled the
 * rest (its report, not a second failure, says so) */
#define MEMVAR_RESERVE 4
/* LOCALs have room past MEMVAR_MAX, dBASE III's count of PRIVATEs and
 * PUBLICs: Clipper sets LOCALs no limit, and a recursive function makes
 * its own at each level (a function with one parameter stopped ~250 deep) */
#define MEMVAR_LOCAL_ROOM 4096
#define MEMVAR_SLOTS   (MEMVAR_MAX + MEMVAR_LOCAL_ROOM + MEMVAR_RESERVE)
extern int memvar_reserve_open;   /* >0 while an error handler runs */
#define MEMVAR_NAMELEN  33
#define MEMVAR_SIGNIFICANT 10   /* Clipper keeps ten characters of a name, and programs lean on it (RL's frm_pagehdr is its .MEM's FRM_PAGEHD) */

/* An array, as Clipper has them: one dimension, any values (arrays too, so
 * a[i][j] and DECLARE a[r,c] nest), resizable, shared by reference --
 * copying a value_t copies the reference.  Arrays live until the program
 * ends (no collector yet: a known debt). */
typedef struct array_s {
    int len;
    int cap;
    value_t *el;
} array_t;

#define ARRAY_ROOM (1 << 24)   /* elements one DECLARE makes at most: what a 64 MB heap could not hold anyway */
array_t *array_new(int len);                  /* len elements, NIL */
array_t *array_new_dims(int rows, int cols);  /* cols > 0: rows arrays of cols */
int  array_resize(array_t *a, int len);       /* grow with NIL, or shrink */
int  array_add(array_t *a, const value_t *v);
value_t val_array(array_t *a);

typedef struct {
    char name[MEMVAR_NAMELEN];
    value_t val;
    int used;
    unsigned hash;      /* of the (upper-case) name: rejects a slot without a string compare */
    int scope_depth;    /* call_depth at which this var was created */
    int is_local;       /* 1 = LOCAL variable, only visible at exact scope */
    int is_public;      /* PUBLIC: no program's return releases it */
    unsigned born;      /* store->born_serial when it was made: what a run made */
    short made_in;      /* the program file it was made in (memvar_maker), -1 none */
} memvar_t;

/* What a variable is besides its value, which a PRIVATE or PARAMETERS
 * hiding it keeps and RETURN gives back with the value: a PUBLIC hidden
 * by a PRIVATE is PUBLIC again (it was a PRIVATE of the caller, released
 * as the caller returned) */
typedef struct {
    int scope_depth;
    int is_public;
    unsigned born;
    short made_in;
} memvar_meta_t;

#define MEMVAR_BUCKETS 512   /* power of two */

typedef struct memvar_store {
    memvar_t vars[MEMVAR_SLOTS];
    /* The used slots chained by name hash: a lookup visits the slots whose
     * names share a bucket, not every live slot */
    short bucket[MEMVAR_BUCKETS];
    short next[MEMVAR_SLOTS];
    int count;
    int hw;             /* slots at or above this index are unused: a lookup walks hw slots, not 256 */
    int current_depth;  /* updated on push/pop frame */
    int nlocal;         /* LOCAL slots in use: none (a dBASE program's case), and a
                           name is never asked whether it is one */
    unsigned born_serial;  /* counts variables made (memvar_t.born) */
    int live_max;       /* the deepest live frame: a block is evaluated at its
                           maker's depth, so a call made from it takes a depth
                           above every live frame, not maker + 1 (which was a
                           live frame's own, and leaving released its LOCALs) */
} memvar_store_t;

/* Bumped whenever an array is declared or freed: name(...) resolves to an array
 * or a function call at compile time, so cached expression trees are dropped. */
extern unsigned memvar_array_gen;

void memvar_init(memvar_store_t *store);
/* CLEAR MEMORY, CLEAR ALL, RESTORE without ADDITIVE: every PRIVATE and
 * PUBLIC, the callers' too (dBASE III, Clipper); LOCALs stay */
void memvar_clear(memvar_store_t *store);
/* PRIVATE ALL [LIKE | EXCEPT skeleton]: text after PRIVATE read as that
 * (MEMVAR_ALL, _LIKE or _EXCEPT, pat the skeleton upper-cased), -1 if it
 * is not; and the names of the PRIVATEs and PUBLICs it takes in */
#define MEMVAR_ALL    0
#define MEMVAR_LIKE   1
#define MEMVAR_EXCEPT 2
int memvar_parse_all(const char *text, char *pat, int patsize);
int memvar_names_matching(const memvar_store_t *store, int how, const char *pat,
                          char (*names)[MEMVAR_NAMELEN], int max);
int  memvar_get_meta(const memvar_store_t *store, const char *name, memvar_meta_t *m);
void memvar_put_meta(memvar_store_t *store, const char *name, const memvar_meta_t *m);
const char *memvar_maker(int made_in);   /* the file of made_in, "" for -1 */
/* Detached locals (memvar.c): which call is now at a depth; whether name
 * is a LOCAL of the current one; the cell the blocks of the current call
 * share for that LOCAL (NULL: none to be had) */
unsigned memvar_frame_serial(int depth);
int memvar_local_here(const memvar_store_t *store, const char *name);
/* Above zero, LOCALs are out of sight: what a macro compiles, TYPE(),
 * M->name see the PRIVATEs and PUBLICs alone, as Clipper's do (its
 * LOCALs are the compiler's, and a macro is compiled at run time) */
extern int memvar_locals_hidden;
array_t *memvar_capture_cell(memvar_store_t *store, const char *name, const value_t *now);
int  memvar_find(const memvar_store_t *store, const char *name, value_t *val);
int  memvar_set(memvar_store_t *store, const char *name, const value_t *val);
value_t val_dbase_stored(const value_t *v);
value_t val_as_variable(const value_t *v);   /* val_dbase_stored under dBASE widths, else as it is */   /* a number as a variable holds it (dBASE widths) */
int  memvar_declare_array(memvar_store_t *store, const char *name, int rows, int cols);
int  memvar_set_elem(memvar_store_t *store, const char *name, int row, int col, const value_t *val);
int  memvar_get_elem(const memvar_store_t *store, const char *name, int row, int col, value_t *val);
int  memvar_set_local(memvar_store_t *store, const char *name, const value_t *val);
int  memvar_release(memvar_store_t *store, const char *name);
void memvar_release_locals(memvar_store_t *store, int depth);
void memvar_release_all(memvar_store_t *store);
/* A program's own variables when it returns: those made at depth since
 * serial after, but PUBLICs and LOCALs (dBASE and Clipper release what a
 * program made without declaring it) */
void memvar_release_made(memvar_store_t *store, int depth, unsigned after);
void memvar_mark_public(memvar_store_t *store, const char *name);
int  memvar_release_matching(memvar_store_t *store, const char *pattern, int like);
int  memvar_pattern_match(const char *name, const char *pat);   /* * and ? in pat */
void memvar_norm(char *dst, const char *name);   /* upper case, ten characters; dst holds MEMVAR_NAMELEN */
void memvar_display(const memvar_store_t *store);

#endif
