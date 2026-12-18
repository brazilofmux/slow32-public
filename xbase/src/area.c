#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include "area.h"
#include "util.h"
#include "gc.h"
#include "expr.h"

/* The work areas, each made when first used: Clipper has 250, and one is
 * 70K -- 250 static ones, which the collector scans, would be 17M; ten
 * were all there were, compiled too (SELECT 11 was "Alias does not
 * exist").  areas[0, nmade) are made. */
static work_area_t *areas[MAX_AREAS];
static int nmade;
static int current_area_idx = 0;

/* How many there may be: dBASE III's ten under the interpreter, the
 * Clipper guide's 250 compiled */
int area_limit(void) { return val_dbase_widths() ? 10 : MAX_AREAS; }
int area_count(void) { return nmade; }

static work_area_t *area_make(int idx) {
    while (nmade <= idx) {
        work_area_t *wa = calloc(1, sizeof *wa);
        if (!wa) return NULL;
        dbf_init(&wa->db);
        wa->relation_target = -1;
        areas[nmade++] = wa;
    }
    return areas[idx];
}

/* What they hold for the collector: a filter's block, a relation's, the
 * values in them (when the areas were static, it scanned them so) */
static void area_gc_scan(void) {
    int i;
    for (i = 0; i < nmade; i++) gc_scan(areas[i], sizeof *areas[i]);
}
static void (*switch_hook)(work_area_t *from, work_area_t *to);

void area_set_switch_hook(void (*hook)(work_area_t *from, work_area_t *to)) {
    switch_hook = hook;
}

void area_init_all(void) {
    int i;
    for (i = 0; i < nmade; i++) {
        free(areas[i]->locks);
        free(areas[i]->format);
        memset(areas[i], 0, sizeof *areas[i]);
        dbf_init(&areas[i]->db);
        areas[i]->relation_target = -1;
    }
    area_make(0);
    gc_add_scanner(area_gc_scan);
    current_area_idx = 0;
}

void area_close_format(work_area_t *wa) {
    free(wa->format);
    wa->format = NULL;
}

void area_unlock(work_area_t *wa) {
    wa->nlocks = 0;
    wa->file_locked = 0;
}

int area_lock_record(work_area_t *wa, uint32_t rec) {
    int i;
    for (i = 0; i < wa->nlocks; i++)
        if (wa->locks[i] == rec) return 0;
    if (wa->nlocks == wa->locks_cap) {
        int cap = wa->locks_cap ? wa->locks_cap * 2 : 8;
        uint32_t *n = realloc(wa->locks, (size_t)cap * sizeof *n);
        if (!n) return -1;
        wa->locks = n;
        wa->locks_cap = cap;
    }
    wa->locks[wa->nlocks++] = rec;
    return 0;
}

void area_unlock_record(work_area_t *wa, uint32_t rec) {
    int i;
    for (i = 0; i < wa->nlocks; i++)
        if (wa->locks[i] == rec) {
            memmove(&wa->locks[i], &wa->locks[i + 1], (size_t)(wa->nlocks - i - 1) * sizeof wa->locks[0]);
            wa->nlocks--;
            return;
        }
}

int area_get_current_idx(void) {
    return current_area_idx;
}

void area_set_current_idx(int idx) {
    if (idx >= 0 && idx < area_limit() && idx != current_area_idx && area_make(idx)) {
        if (switch_hook) switch_hook(areas[current_area_idx], areas[idx]);
        current_area_idx = idx;
    }
}

work_area_t *area_get(int idx) {
    if (idx >= 0 && idx < area_limit())
        return area_make(idx);
    return NULL;
}

work_area_t *area_get_current(void) {
    return areas[current_area_idx];
}

static int alias_token_len(const char *alias) {
    int len = 0;
    if (!alias) return 0;
    while (alias[len] && is_ident_char(alias[len])) len++;
    return len;
}

int area_resolve_alias(const char *alias) {
    int i;
    int len;
    char c;

    len = alias_token_len(alias);
    if (len == 0) return -1;

    /* 1. Try numeric 1-10 (token must be all digits) */
    if (alias[0] >= '0' && alias[0] <= '9') {
        int val = 0;
        for (i = 0; i < len; i++) {
            if (alias[i] < '0' || alias[i] > '9') {
                val = -1;
                break;
            }
            val = val * 10 + (alias[i] - '0');
        }
        if (val >= 1 && val <= area_limit())
            return val - 1;
    }

    /* 2. Try single letter A-J */
    if (len == 1) {
        c = alias[0];
        if (c >= 'a' && c <= 'z') c -= 32;
        if (c >= 'A' && c <= 'J')
            return c - 'A';
    }

    /* 3. Try named alias (token length must match) */
    for (i = 0; i < nmade; i++) {
        if (areas[i]->alias[0]) {
            int alen = (int)strlen(areas[i]->alias);
            if (alen == len && str_nicmp(areas[i]->alias, alias, len) == 0)
                return i;
        }
    }

    return -1;
}

dbf_t *area_lookup_dbf(const char *alias) {
    work_area_t *wa = area_get(area_resolve_alias(alias));
    return wa ? &wa->db : NULL;
}

/* How many work areas have this file open (the same .DBF may be USEd twice). */
int area_open_count(const char *filename) {
    int i, n = 0;
    for (i = 0; i < nmade; i++) {
        dbf_t *db = &areas[i]->db;
        if (dbf_is_open(db) && str_icmp(db->filename, filename) == 0) n++;
    }
    return n;
}

void area_invalidate_others(const char *filename, const dbf_t *except) {
    int i;
    for (i = 0; i < nmade; i++) {
        dbf_t *db = &areas[i]->db;
        if (db != except && dbf_is_open(db) && str_icmp(db->filename, filename) == 0)
            dbf_cache_invalidate(db);
    }
}

/* A table about to be opened again (CREATE FROM, APPEND FROM, a second
 * USE): what the areas that have it hold, the record and the count, on
 * disk first -- CREATE FROM read the structure without the field just
 * appended to it */
void area_sync_file(const char *filename) {
    int i;
    for (i = 0; i < nmade; i++) {
        dbf_t *db = &areas[i]->db;
        if (dbf_is_open(db) && str_icmp(db->filename, filename) == 0) {
            dbf_flush_record(db);
            if (db->header_dirty) {
                dbf_write_header_counts(db);
                db->header_dirty = 0;
            }
            fflush(db->fp);
        }
    }
}

void area_invalidate_all(const char *filename) {
    int i;
    for (i = 0; i < nmade; i++) {
        dbf_t *db = &areas[i]->db;
        if (dbf_is_open(db) && str_icmp(db->filename, filename) == 0) {
            dbf_cache_invalidate(db);
        }
    }
}
