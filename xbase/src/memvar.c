#include <stdio.h>
#include <string.h>
#include <math.h>
#include <ctype.h>
#include <stdlib.h>
#include "memvar.h"
#include "gc.h"
#include "program.h"
#include "util.h"

unsigned memvar_array_gen;

/* Arrays are shared by reference and not collected: "freeing" one (its
 * variable released or overwritten) leaves it to whoever else holds it.
 * The generation still moves, as name(...) may now parse differently. */
static void array_free(array_t *arr) {
    (void)arr;
    memvar_array_gen++;
}

array_t *array_new(int len) {
    array_t *a = calloc(1, sizeof(array_t));
    int i;
    if (!a) return NULL;
    if (len < 0) len = 0;
    a->cap = len > 4 ? len : 4;
    a->el = calloc((size_t)a->cap, sizeof(value_t));
    if (!a->el) { free(a); return NULL; }
    gc_register(a, GC_ARRAY, sizeof(array_t) + (size_t)a->cap * sizeof(value_t));
    for (i = 0; i < len; i++) a->el[i] = val_nil();
    a->len = len;
    return a;
}

array_t *array_new_dims(int rows, int cols) {
    array_t *a = array_new(rows);
    int i;
    if (!a || cols <= 0) return a;
    for (i = 0; i < rows; i++) {
        array_t *row = array_new(cols);
        if (!row) return NULL;
        a->el[i] = val_array(row);
    }
    return a;
}

int array_resize(array_t *a, int len) {
    int i;
    if (len < 0) len = 0;
    if (len > a->cap) {
        int cap = a->cap * 2 > len ? a->cap * 2 : len;
        value_t *n = realloc(a->el, (size_t)cap * sizeof(value_t));
        if (!n) return -1;
        a->el = n;
        a->cap = cap;
    }
    for (i = a->len; i < len; i++) a->el[i] = val_nil();
    a->len = len;
    return 0;
}

int array_add(array_t *a, const value_t *v) {
    if (array_resize(a, a->len + 1) != 0) return -1;
    a->el[a->len - 1] = *v;
    return 0;
}

value_t val_array(array_t *a) {
    value_t v = val_nil();
    v.type = VAL_ARRAY;
    v.array = a;
    return v;
}

/* FNV-1a over the upper-case name.  Slots are ~300 bytes, so a lookup that
 * walked all 256 with a case-insensitive compare touched 77KB; now it walks
 * the live prefix and compares one word per slot. */

/* A name as the store keeps it: upper case, and ten characters, as Clipper
 * keeps them (RL's frm_pagehdr is the FRM_PAGEHD its .MEM file holds) */
void memvar_norm(char *dst, const char *name) {
    int i = 0;
    while (name[i] && i < MEMVAR_SIGNIFICANT) { dst[i] = (char)toupper((unsigned char)name[i]); i++; }
    dst[i] = '\0';
}

static unsigned name_hash(const char *s) {
    unsigned h = 2166136261u;
    while (*s) { h ^= (unsigned char)*s++; h *= 16777619u; }
    return h;
}

static void slot_link(memvar_store_t *store, int i) {
    int b = (int)(store->vars[i].hash & (MEMVAR_BUCKETS - 1));
    store->next[i] = store->bucket[b];
    store->bucket[b] = (short)i;
}

/* Slot i leaves use: off its chain, then marked free */
static void slot_free(memvar_store_t *store, int i) {
    short *pp = &store->bucket[store->vars[i].hash & (MEMVAR_BUCKETS - 1)];
    while (*pp >= 0) {
        if (*pp == i) { *pp = store->next[i]; break; }
        pp = &store->next[*pp];
    }
    if (store->vars[i].is_local) store->nlocal--;
    store->vars[i].used = 0;
}

int memvar_reserve_open;

/* Whether a new variable may be made: MEMVAR_MAX PRIVATEs and PUBLICs,
 * LOCALs past them, and the reserve too while a handler runs */
static int memvar_max(void) {
    return val_dbase_widths() ? MEMVAR_MAX_DBASE : MEMVAR_MAX;
}

static int memvar_room(const memvar_store_t *store, int local) {
    int extra = memvar_reserve_open > 0 ? MEMVAR_RESERVE : 0;
    if (local) return store->count < MEMVAR_MAX + MEMVAR_LOCAL_ROOM + extra;
    return store->count - store->nlocal < memvar_max() + extra;
}

static void hw_grow(memvar_store_t *store, int i) { if (i + 1 > store->hw) store->hw = i + 1; }
static void hw_shrink(memvar_store_t *store) { while (store->hw > 0 && !store->vars[store->hw - 1].used) store->hw--; }

void memvar_init(memvar_store_t *store) {
    int i;
    for (i = 0; i < MEMVAR_SLOTS; i++)
        store->vars[i].used = 0;
    for (i = 0; i < MEMVAR_BUCKETS; i++)
        store->bucket[i] = -1;
    store->count = 0;
    store->hw = 0;
    store->born_serial = 0;
    store->nlocal = 0;
}

/* The slot an upper-cased name resolves to at the current depth: a LOCAL
 * made at this depth shadows everything of that name; a LOCAL of any other
 * depth is invisible; otherwise the first PRIVATE/PUBLIC.  -1 if none.
 * (LOCAL used to release the variable it shadowed, so a callee saw nothing
 * and the caller's value was gone on return: GitHub issue 113.) */
int memvar_locals_hidden;

static int memvar_slot_ex(const memvar_store_t *store, const char *uname, unsigned h, int locals) {
    int i, best = -1, local = -1;
    /* The chain is in no particular order, so "first" is the lowest slot */
    for (i = store->bucket[h & (MEMVAR_BUCKETS - 1)]; i >= 0; i = store->next[i]) {
        if (store->vars[i].hash == h && strcmp(store->vars[i].name, uname) == 0) {
            if (store->vars[i].is_local) {
                if (locals && store->vars[i].scope_depth == store->current_depth &&
                    (local < 0 || i < local)) local = i;
                continue;
            }
            if (best < 0 || i < best) best = i;
        }
    }
    return local >= 0 ? local : best;
}

/* What a name means here: the LOCAL unless LOCALs are hidden (a macro,
 * M->), else the PRIVATE or PUBLIC */
static int memvar_slot(const memvar_store_t *store, const char *uname, unsigned h) {
    return memvar_slot_ex(store, uname, h, !memvar_locals_hidden);
}

int memvar_find(const memvar_store_t *store, const char *name, value_t *val) {
    int i;
    char uname[64];
    /* Stored names are upper-case (memvar_set, memvar_set_local): one
     * upper-casing of the query and a first-byte reject replace a
     * case-insensitive compare against every used slot. */
    unsigned h;
    memvar_norm(uname, name);
    h = name_hash(uname);
    i = memvar_slot(store, uname, h);
    if (i < 0) return -1;
    *val = store->vars[i].val;
    return 0;
}

/* A number as a variable holds it (dBASE III): ten wide when its value
 * fits in ten columns, else as wide as the expression that made it
 * (x = x + 1 stays ten; 13 digits from a 25-wide product stay 25; an
 * overflow keeps the expression's whole width) */
/* A value as a variable holds it: an assignment, a parameter (dBASE III
 * sizes DO P WITH 21's n as x = 21's), a function's result */
value_t val_as_variable(const value_t *v) {
    return v->type == VAL_NUM && val_dbase_widths() ? val_dbase_stored(v) : *v;
}

value_t val_dbase_stored(const value_t *v) {
    value_t w = *v;
    int need = 99, whole = val_int_width(v) + (v->ndec > 0 ? v->ndec + 1 : 0);
    if (v->type != VAL_NUM) return w;
    if (isfinite(v->num)) {
        double a = fabs(v->num);
        need = 1;
        while (a >= 10.0 && need < 40) { a /= 10.0; need++; }
        if (v->num < 0) need++;
    }
    if (need <= 10) w.nwidth = 10;
    else if (need < 99) w.nwidth = (short)(whole > need ? whole : need);
    else w.nwidth = (short)whole;
    return w;
}

/* The program files variables were made in, which DISPLAY MEMORY names */
#define MAKERS 64
static char makers[MAKERS][64];
static int nmakers;
static short last_maker = -1;

static short maker_now(void) {
    const char *f = prog_current_file();
    int i;
    if (!f || !*f) return -1;
    if (last_maker >= 0 && strcmp(makers[last_maker], f) == 0) return last_maker;
    for (i = 0; i < nmakers; i++)
        if (strcmp(makers[i], f) == 0) break;
    if (i == nmakers) {
        if (nmakers == MAKERS) return -1;
        str_copy(makers[nmakers++], f, sizeof makers[0]);
    }
    return last_maker = (short)i;
}

const char *memvar_maker(int made_in) {
    return made_in >= 0 && made_in < nmakers ? makers[made_in] : "";
}

int memvar_get_meta(const memvar_store_t *store, const char *name, memvar_meta_t *m) {
    char uname[MEMVAR_NAMELEN];
    int i;
    memvar_norm(uname, name);
    i = memvar_slot(store, uname, name_hash(uname));
    if (i < 0) return -1;
    m->scope_depth = store->vars[i].scope_depth;
    m->is_public = store->vars[i].is_public;
    m->born = store->vars[i].born;
    m->made_in = store->vars[i].made_in;
    return 0;
}

void memvar_put_meta(memvar_store_t *store, const char *name, const memvar_meta_t *m) {
    char uname[MEMVAR_NAMELEN];
    int i;
    memvar_norm(uname, name);
    i = memvar_slot(store, uname, name_hash(uname));
    if (i < 0 || store->vars[i].is_local) return;
    store->vars[i].scope_depth = m->scope_depth;
    store->vars[i].is_public = m->is_public;
    store->vars[i].born = m->born;
    store->vars[i].made_in = m->made_in;
}

int memvar_set(memvar_store_t *store, const char *name, const value_t *val) {
    int i;
    char uname[MEMVAR_NAMELEN];

    memvar_norm(uname, name);

    unsigned h = name_hash(uname);

    /* Update existing: the LOCAL of this depth if there is one, else the PRIVATE/PUBLIC */
    i = memvar_slot(store, uname, h);
    if (i >= 0) {
        store->vars[i].val = *val;
        return 0;
    }

    /* Find free slot */
    for (i = 0; memvar_room(store, 0) && i < MEMVAR_SLOTS; i++) {
        if (!store->vars[i].used) {
            str_copy(store->vars[i].name, uname, MEMVAR_NAMELEN);
            store->vars[i].hash = name_hash(store->vars[i].name);
            store->vars[i].val = *val;
            store->vars[i].used = 1;
            slot_link(store, i);
            store->vars[i].scope_depth = store->current_depth;
            store->vars[i].is_local = 0;
            store->vars[i].is_public = 0;
            store->vars[i].born = ++store->born_serial;
            store->vars[i].made_in = maker_now();
            store->count++;
            hw_grow(store, i);
            return 0;
        }
    }

    prog_error(ERR_TOO_MANY_VARS, "Too many memory variables");
    return -1;
}

int memvar_set_local(memvar_store_t *store, const char *name, const value_t *val) {
    int i;
    char uname[MEMVAR_NAMELEN];

    memvar_norm(uname, name);

    /* A second LOCAL of the name at this depth resets it; a PRIVATE or
     * PUBLIC of the name is left alone, shadowed until memvar_release_locals. */
    i = memvar_slot_ex(store, uname, name_hash(uname), 1);
    if (i >= 0 && store->vars[i].is_local) {
        store->vars[i].val = *val;
        return 0;
    }

    /* Find free slot */
    for (i = 0; memvar_room(store, 1) && i < MEMVAR_SLOTS; i++) {
        if (!store->vars[i].used) {
            str_copy(store->vars[i].name, uname, MEMVAR_NAMELEN);
            store->vars[i].hash = name_hash(store->vars[i].name);
            store->vars[i].val = *val;
            store->vars[i].used = 1;
            slot_link(store, i);
            store->vars[i].scope_depth = store->current_depth;
            store->vars[i].is_local = 1;
            store->vars[i].is_public = 0;
            store->vars[i].born = ++store->born_serial;
            store->vars[i].made_in = maker_now();
            store->nlocal++;
            store->count++;
            hw_grow(store, i);
            return 0;
        }
    }

    prog_error(ERR_TOO_MANY_VARS, "Too many memory variables");
    return -1;
}

int memvar_release(memvar_store_t *store, const char *name) {
    int i;
    char uname[64];
    memvar_norm(uname, name);
    i = memvar_slot(store, uname, name_hash(uname));
    if (i < 0) return -1;
    slot_free(store, i);
    store->count--;
    hw_shrink(store);
    return 0;
}

/* ---- LOCALs a code block outlives (Clipper's detached locals) ----
 * Each call is told apart from the next at the same depth by a serial.
 * The blocks one call makes share one cell per LOCAL they name (a
 * one-element array, which the collector traces through the blocks and,
 * while the call runs, through this table in bss); when the call
 * returns, each LOCAL's last value goes into its cell, so the blocks go
 * on sharing the variable -- one's change is the other's. */
#define CAP_DEPTHS 4096
#define CAP_MAX    1024
static unsigned cap_serial_at[CAP_DEPTHS];   /* the call now at each depth */
static unsigned cap_next = 1;
static struct {
    int depth;
    unsigned serial;
    char name[MEMVAR_NAMELEN];
    array_t *cell;
} cap_reg[CAP_MAX];
static int ncap_reg;

unsigned memvar_frame_serial(int depth) {
    return depth >= 0 && depth < CAP_DEPTHS ? cap_serial_at[depth] : 0;
}

int memvar_local_here(const memvar_store_t *store, const char *name) {
    char uname[64];
    int i;
    if (!store->nlocal) return 0;
    memvar_norm(uname, name);
    i = memvar_slot(store, uname, name_hash(uname));
    return i >= 0 && store->vars[i].is_local && store->vars[i].scope_depth == store->current_depth;
}

array_t *memvar_capture_cell(memvar_store_t *store, const char *name, const value_t *now) {
    int depth = store->current_depth, i;
    unsigned serial;
    char uname[64];
    if (depth < 0 || depth >= CAP_DEPTHS) return NULL;
    serial = cap_serial_at[depth];
    memvar_norm(uname, name);
    for (i = 0; i < ncap_reg; i++)
        if (cap_reg[i].depth == depth && cap_reg[i].serial == serial &&
            strcmp(cap_reg[i].name, uname) == 0) return cap_reg[i].cell;
    if (ncap_reg >= CAP_MAX) return NULL;   /* full: the block keeps a copy of its own */
    {
        array_t *cell = array_new(1);
        if (!cell) return NULL;
        cell->el[0] = *now;
        cap_reg[ncap_reg].depth = depth;
        cap_reg[ncap_reg].serial = serial;
        str_copy(cap_reg[ncap_reg].name, uname, MEMVAR_NAMELEN);
        cap_reg[ncap_reg].cell = cell;
        ncap_reg++;
        return cell;
    }
}

/* The call at depth is returning: its captured LOCALs' last values into
 * their cells, and the next call there a new serial */
static void capture_detach(memvar_store_t *store, int depth) {
    int i, j = 0, saved = store->current_depth;
    unsigned serial;
    if (depth < 0 || depth >= CAP_DEPTHS) return;
    serial = cap_serial_at[depth];
    store->current_depth = depth;
    for (i = 0; i < ncap_reg; i++) {
        if (cap_reg[i].depth == depth && cap_reg[i].serial == serial) {
            value_t v;
            if (memvar_find(store, cap_reg[i].name, &v) == 0) cap_reg[i].cell->el[0] = v;
            continue;   /* dropped from the table: the blocks hold the cell now */
        }
        cap_reg[j++] = cap_reg[i];
    }
    for (i = j; i < ncap_reg; i++) cap_reg[i].cell = NULL;
    ncap_reg = j;
    store->current_depth = saved;
    cap_serial_at[depth] = cap_next++;
}

/* The LOCALs of a scope, on its RETURN. */
void memvar_release_locals(memvar_store_t *store, int depth) {
    int i;
    capture_detach(store, depth);
    for (i = 0; i < store->hw; i++) {
        if (!store->vars[i].used || !store->vars[i].is_local ||
            store->vars[i].scope_depth != depth) continue;
        slot_free(store, i);
        store->count--;
    }
    hw_shrink(store);
}

void memvar_release_made(memvar_store_t *store, int depth, unsigned after) {
    int i;
    for (i = 0; i < store->hw; i++) {
        const memvar_t *v = &store->vars[i];
        if (!v->used || v->is_local || v->is_public || v->scope_depth != depth || v->born <= after)
            continue;
        slot_free(store, i);
        store->count--;
    }
    hw_shrink(store);
}

void memvar_mark_public(memvar_store_t *store, const char *name) {
    char uname[MEMVAR_NAMELEN];
    int i;
    memvar_norm(uname, name);
    i = memvar_slot(store, uname, name_hash(uname));
    if (i >= 0) store->vars[i].is_public = 1;
}

void memvar_clear(memvar_store_t *store) {
    int i;
    for (i = 0; i < store->hw; i++) {
        if (!store->vars[i].used || store->vars[i].is_local) continue;
        slot_free(store, i);
        store->count--;
    }
    hw_shrink(store);
}

void memvar_release_all(memvar_store_t *store) {
    int i;
    for (i = 0; i < MEMVAR_SLOTS; i++) {
        if (!store->vars[i].used) continue;
        /* Only release variables created at or below current scope */
        if (store->vars[i].scope_depth < store->current_depth) continue;
        slot_free(store, i);
        store->count--;
    }
    hw_shrink(store);
}

/* Case-insensitive wildcard match: '*' and '?' */
int memvar_pattern_match(const char *name, const char *pat) {
    return str_like(name, pat);
}

int memvar_parse_all(const char *text, char *pat, int patsize) {
    const char *q;
    int how = MEMVAR_ALL, n = 0;
    while (*text == ' ' || *text == '\t') text++;
    if (!str_imatch(text, "ALL")) return -1;
    q = text + 3;
    if (*q && *q != ' ' && *q != '\t') return -1;   /* a name beginning ALL */
    while (*q == ' ' || *q == '\t') q++;
    if (str_imatch(q, "LIKE") && (q[4] == ' ' || q[4] == '\t')) how = MEMVAR_LIKE, q += 4;
    else if (str_imatch(q, "EXCEPT") && (q[6] == ' ' || q[6] == '\t')) how = MEMVAR_EXCEPT, q += 6;
    else if (*q) return -1;
    while (*q == ' ' || *q == '\t') q++;
    while (*q && *q != ' ' && *q != '\t' && n < patsize - 1) pat[n++] = *q++;
    pat[n] = '\0';
    str_upper(pat);
    return how == MEMVAR_ALL || n > 0 ? how : -1;
}

int memvar_names_matching(const memvar_store_t *store, int how, const char *pat,
                          char (*names)[MEMVAR_NAMELEN], int max) {
    int i, n = 0;
    for (i = 0; i < store->hw && n < max; i++) {
        const memvar_t *v = &store->vars[i];
        int m;
        if (!v->used || v->is_local) continue;
        m = how == MEMVAR_ALL || (memvar_pattern_match(v->name, pat) == (how == MEMVAR_LIKE));
        if (m) str_copy(names[n++], v->name, MEMVAR_NAMELEN);
    }
    return n;
}

int memvar_release_matching(memvar_store_t *store, const char *pattern, int like) {
    int i, count = 0;
    for (i = 0; i < MEMVAR_SLOTS; i++) {
        if (!store->vars[i].used) continue;
        /* Only release variables created at or below current scope */
        if (store->vars[i].scope_depth < store->current_depth) continue;
        int matches = memvar_pattern_match(store->vars[i].name, pattern);
        if ((like && matches) || (!like && !matches)) {
            slot_free(store, i);
            store->count--;
            count++;
        }
    }
    hw_shrink(store);
    return count;
}

int memvar_declare_array(memvar_store_t *store, const char *name, int rows, int cols) {
    value_t v;
    array_t *arr;

    /* none is an empty array (Clipper's); as many as memory holds, where
     * Clipper stops at 4,096 */
    if (rows < 0 || cols < 0 || rows > ARRAY_ROOM || cols > ARRAY_ROOM ||
        (double)rows * (cols ? cols : 1) > ARRAY_ROOM) return -1;
    arr = array_new_dims(rows, cols);
    if (!arr) return -1;
    v = val_array(arr);
    memvar_array_gen++;
    return memvar_set(store, name, &v) < 0 ? -2 : 0;   /* no slot: memvar_set told */
}

/* The element row (1-based) of the array name, or with col >= 0, element
 * col of that element (a nested array): name[row] / name[row,col]; col
 * < 0 means no second index */
static value_t *elem_ref(const memvar_store_t *store, const char *name, int row, int col, int *err) {
    value_t mv;
    array_t *arr;
    *err = -1;
    if (memvar_find(store, name, &mv) != 0 || mv.type != VAL_ARRAY || !mv.array) return NULL;
    arr = mv.array;
    *err = -2;
    if (row < 1 || row > arr->len) return NULL;
    if (col < 0) return &arr->el[row - 1];
    if (arr->el[row - 1].type != VAL_ARRAY || !arr->el[row - 1].array) return NULL;
    arr = arr->el[row - 1].array;
    if (col < 1 || col > arr->len) return NULL;
    return &arr->el[col - 1];
}

int memvar_set_elem(memvar_store_t *store, const char *name, int row, int col, const value_t *val) {
    int err;
    value_t *p = elem_ref(store, name, row, col, &err);
    if (!p) return err;
    *p = *val;
    return 0;
}

int memvar_get_elem(const memvar_store_t *store, const char *name, int row, int col, value_t *val) {
    int err;
    value_t *p = elem_ref(store, name, row, col, &err);
    if (!p) return err;
    *val = *p;
    return 0;
}

/* DISPLAY MEMORY, laid out as dBASE III PLUS lays it out: in the order the
 * variables were made, each with its scope, a PRIVATE hidden by a later
 * one marked so, a number with its digits to eight places beside it, and
 * from column 68 the program that made it (not for a PUBLIC); then the
 * count and the bytes dBASE III would give them (a string its length and
 * two, a number or date nine, a logical two).  There is no 6,000-byte
 * pool here, so no bytes available are told. */
typedef struct {
    const char *name;
    value_t val;
    int pub, local, hidden;
    unsigned born;
    short made_in;
} shown_t;

typedef struct {
    shown_t *e;
    int n, cap;
} shown_list_t;

static void shown_add(shown_list_t *s, const char *name, const value_t *val, int pub, int local,
                      int hidden, unsigned born, short made_in) {
    if (s->n == s->cap) {
        shown_t *e = realloc(s->e, (size_t)(s->cap ? s->cap * 2 : 64) * sizeof *e);
        if (!e) return;
        s->e = e;
        s->cap = s->cap ? s->cap * 2 : 64;
    }
    s->e[s->n].name = name;
    s->e[s->n].val = *val;
    s->e[s->n].pub = pub;
    s->e[s->n].local = local;
    s->e[s->n].hidden = hidden;
    s->e[s->n].born = born;
    s->e[s->n].made_in = made_in;
    s->n++;
}

static void shown_hidden(const char *name, const value_t *val, const memvar_meta_t *m, void *arg) {
    shown_add(arg, name, val, m->is_public, 0, 1, m->born, m->made_in);
}

static long shown_line(const shown_t *e) {
    char line[512], buf[256];
    int n;
    long bytes = 0;
    n = snprintf(line, sizeof line, "%-12s%-6s%s", e->name,
                 e->local ? "local" : e->pub ? "pub" : "priv", e->hidden ? "(hidden)  " : "");
    val_to_string(&e->val, buf, sizeof buf);
    switch (e->val.type) {
    case VAL_NUM: {
        char num[64], exact[64];
        const char *dot;
        int intlen, dec = 8;
        snprintf(num, sizeof num, "%.*f", e->val.ndec > 0 ? e->val.ndec : 0, e->val.num);
        dot = strchr(num, '.');
        intlen = dot ? (int)(dot - num) : (int)strlen(num);
        while (snprintf(exact, sizeof exact, "%19.*f", dec, e->val.num) > 19 && dec > 0) dec--;
        n += snprintf(line + n, sizeof line - n, "N  %*s%s  (%s)", intlen < 10 ? 10 - intlen : 0, "",
                      num, exact);
        bytes = 9;
        break;
    }
    case VAL_CHAR:
        n += snprintf(line + n, sizeof line - n, "C  \"%s\"", buf);
        bytes = val_len(&e->val) + 2;
        break;
    case VAL_DATE:
        n += snprintf(line + n, sizeof line - n, "D  %s", buf);
        bytes = 9;
        break;
    case VAL_LOGIC:
        n += snprintf(line + n, sizeof line - n, "L  %s", buf);
        bytes = 2;
        break;
    case VAL_ARRAY: {
        array_t *arr = e->val.array;
        if (arr->len > 0 && arr->el[0].type == VAL_ARRAY && arr->el[0].array)
            n += snprintf(line + n, sizeof line - n, "A  [%d,%d]", arr->len, arr->el[0].array->len);
        else
            n += snprintf(line + n, sizeof line - n, "A  [%d]", arr->len);
        break;
    }
    default:
        n += snprintf(line + n, sizeof line - n, "U  %s", buf);
        break;
    }
    if (n >= (int)sizeof line) n = (int)sizeof line - 1;
    if (!e->pub && e->made_in >= 0)
        snprintf(line + n, sizeof line - n, "%*s%s", n < 68 ? 68 - n : 1, "", memvar_maker(e->made_in));
    printf("%s\n", line);
    return bytes;
}

void memvar_display(const memvar_store_t *store) {
    shown_list_t s = {NULL, 0, 0};
    long bytes = 0;
    int i, j, visible = 0;

    for (i = 0; i < store->hw; i++) {
        const memvar_t *v = &store->vars[i];
        if (!v->used) continue;
        shown_add(&s, v->name, &v->val, v->is_public, v->is_local, 0, v->born, v->made_in);
        visible++;
    }
    prog_each_hidden(shown_hidden, &s);
    for (i = 1; i < s.n; i++) {   /* in the order they were made */
        shown_t t = s.e[i];
        for (j = i; j > 0 && s.e[j - 1].born > t.born; j--) s.e[j] = s.e[j - 1];
        s.e[j] = t;
    }
    for (i = 0; i < s.n; i++) bytes += shown_line(&s.e[i]);
    printf("%5d variables defined, %8ld bytes used\n", s.n, bytes);
    printf("%5d variables available\n", memvar_max() - visible > 0 ? memvar_max() - visible : 0);
    free(s.e);
}
