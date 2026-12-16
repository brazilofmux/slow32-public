/* builtin_names.c -- the builtins' names and argument counts, without
 * their functions (builtins.def): enough for the checker (strict.c),
 * and for s32-bc, which links sbasic's front end on the host without
 * the interpreter. */
#include <string.h>
#include "builtin.h"

static const struct { const char *name; int min, max; } names[] = {
#define BUILTIN(name, fn, min, max) { name, min, max },
#include "builtins.def"
#undef BUILTIN
};

/* SLOW BASIC's own functions, names a QuickBASIC program is free to use */
static const char *const extensions[] = {
    "ATN2", "ASIN", "ACOS", "SINH", "COSH", "TANH", "ASINH", "ACOSH", "ATANH", "LOG10",
    "LOG2", "ROUND", "MIN", "MAX", "FLOOR", "CEIL", "INSTRREV", "TRIM$", "BIN$",
    "REPLACE$", "REVERSE$", "DIR$", "CURDIR$", "FILEEXISTS" };

#define NNAMES (int)(sizeof names / sizeof names[0])

/* The builtin of a name: an open hash of the table's indices (+1; 0 is
 * empty), made on first use, so a name that is no builtin -- every
 * variable and array the parser and the evaluator ask about -- costs a
 * hash and seldom a comparison */
#define HASH 1024
static unsigned short hash[HASH];
static char hashed;
static char extension[NNAMES];      /* one of extensions[] */

/* the extensions this program has for arrays or procedures of its own
 * (parser.c's own_names): no builtins while it is loaded */
static char owned[NNAMES];

static unsigned bucket(const char *s) {
    unsigned h = 5381;
    while (*s) h = h * 33 + (unsigned char)*s++;
    return h & (HASH - 1);
}

static int any_index(const char *name) {
    if (!hashed) {
        for (int i = 0; i < NNAMES; i++) {
            unsigned b = bucket(names[i].name);
            while (hash[b]) b = (b + 1) & (HASH - 1);
            hash[b] = (unsigned short)(i + 1);
        }
        hashed = 1;
        for (int k = 0; k < (int)(sizeof extensions / sizeof extensions[0]); k++)
            extension[any_index(extensions[k])] = 1;
    }
    for (unsigned b = bucket(name); hash[b]; b = (b + 1) & (HASH - 1))
        if (strcmp(names[hash[b] - 1].name, name) == 0) return hash[b] - 1;
    return -1;
}

/* its index in builtins.def, or -1 */
int builtin_index(const char *name) {
    int i = any_index(name);
    return i >= 0 && owned[i] ? -1 : i;
}

int builtin_extension(const char *name) {
    int i = any_index(name);
    return i >= 0 && extension[i];
}

/* t[c] set for each letter, either case, that one's name begins with */
void builtin_extension_letters(unsigned char t[256]) {
    for (int i = 0; i < (int)(sizeof extensions / sizeof extensions[0]); i++) {
        t[(unsigned char)extensions[i][0]] = 1;
        t[(unsigned char)extensions[i][0] + 32] = 1;
    }
}

void builtin_own_none(void) { memset(owned, 0, sizeof owned); }

void builtin_own(const char *name) {
    int i = any_index(name);
    if (i >= 0 && extension[i]) owned[i] = 1;
}

/* the i'th name owned, or NULL */
const char *builtin_owned_name(int i) {
    for (int k = 0; k < NNAMES; k++)
        if (owned[k] && i-- == 0) return names[k].name;
    return NULL;
}

/* name, written with no ( after it, is a builtin's: an extension that
 * wants arguments is then a variable of that name, as in QuickBASIC */
int builtin_bare(const char *name) {
    int i = builtin_index(name);
    return i >= 0 && (names[i].min == 0 || !extension[i]);
}

int builtin_exists(const char *name) { return builtin_index(name) >= 0; }

/* the arguments a builtin takes, at least *min and at most *max (-1:
 * any number); 0 when name is no builtin.  The counts are the ones each
 * function checks when it runs; strict.c holds a call to them at load
 * time, as QuickBASIC does (NBS P143-P155). */
int builtin_arity(const char *name, int *min, int *max) {
    int i = builtin_index(name);
    if (i < 0) return 0;
    *min = names[i].min;
    *max = names[i].max;
    return 1;
}
