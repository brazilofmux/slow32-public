#ifndef SBASIC_ENV_H
#define SBASIC_ENV_H

#include "value.h"
#include "error.h"

/* Hash table entry for variable storage */
typedef struct var_entry {
    char name[64];
    value_t value;
    int is_const;           /* 1 if CONST variable */
    int fixlen;             /* AS STRING * n: n (every store cut or padded to it); else 0 */
    value_t *link;          /* non-NULL → reads/writes go through this pointer (SHARED) */
    struct var_entry *next;
} var_entry_t;

#define ENV_HASH_SIZE 127

/* Environment (scope) */
typedef struct env {
    struct env *parent;    /* enclosing scope (NULL for global) */
    unsigned nbuckets;     /* ENV_HASH_SIZE, or fewer for a call's scope */
    var_entry_t *table[];
} env_t;

/* Hook for DEFTYPE: if set, called to determine the default type
   for a bare variable name (no $/%/# suffix).  First letter is passed. */
extern val_type_t (*env_deftype_hook)(char first_letter);

/* Bumped whenever variables a running activation may hold pointers to
 * are freed (env_clear; not env_destroy, a call's scope at its end): a
 * pointer to a variable's value stays good while it is unchanged
 * (compiled programs cache them) */
extern unsigned env_generation;

/* Create/destroy/clear environment */
env_t *env_create(env_t *parent);
/* a scope of few variables (a SUB's call, a DEF FN's): a small table,
 * quick to make and to free */
env_t *env_create_sized(env_t *parent, unsigned nbuckets);
void env_destroy(env_t *env);
void env_clear(env_t *env);
void env_zero(env_t *env);      /* CLEAR: the variables as they started, CONSTs kept */

/* Get variable value. Auto-creates with default if not found in any scope.
   Returns pointer to stored value (valid until next env operation). */
value_t *env_get(env_t *env, const char *name);

/* A new variable in a scope that has none of the name (a call's
 * parameter), set: env_set without the search */
void env_bind(env_t *env, const char *name, const value_t *val);

/* Set variable in current scope */
void env_set(env_t *env, const char *name, const value_t *val);

/* Set variable in global (root) scope */
/* the scope env is in: itself, or the one a DEF FN's parameters are in */
env_t *env_root(env_t *env);
void env_set_global(env_t *env, const char *name, const value_t *val);

/* Check if variable exists in this scope (not parent) */
int env_has_local(env_t *env, const char *name);

/* Check if variable exists in any scope (without auto-creating) */
int env_exists(env_t *env, const char *name);

/* The variable's value if it exists in any scope, else NULL (nothing
 * created) */
value_t *env_lookup(env_t *env, const char *name);

/* Set variable as const (creates and marks const) */
void env_set_const(env_t *env, const char *name, const value_t *val);

/* Check if a variable is const (searches scope chain) */
int env_is_const(env_t *env, const char *name);

/* Link a local variable to an external value (for SHARED) */
void env_link(env_t *env, const char *name, value_t *target, int fixlen);

/* name's entry, in the scope chain, made in env if it is in none */
var_entry_t *env_entry(env_t *env, const char *name);

/* a fixed-length string variable's length (DIM x AS STRING * n), else 0 */
int env_fixlen(env_t *env, const char *name);

#endif
