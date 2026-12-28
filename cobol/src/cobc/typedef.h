/* s32-cobc: TYPEDEF and TYPE.  A part of one translation unit, included by
 * s32-cobc.c in order; not a header to include anywhere else. */

/* ---- TYPEDEF and TYPE (COBOL 2002 13.18.58, 13.18.57; cobol ISSUES-79) ----
 * The TYPE clause is "as though the data description identified by
 * type-name-1 had been coded in place of the TYPE clause", subordinate
 * level-numbers adjusted (13.18.57.4 rules 1-2): so it is expanded here,
 * over the tokens, before anything is parsed.  A TYPEDEF entry and its
 * subordinates are recorded -- its clauses without TYPEDEF, GLOBAL and the
 * name, its subordinate entries with levels relative to it -- and dropped:
 * a type declaration has no storage (13.18.58.4 rule 2).  Each TYPE [TO]
 * name is replaced by the type's clauses, and its subordinate entries
 * follow the entry.  Types are defined before use, and a type's own
 * TYPE clauses are expanded as it is recorded. */
typedef struct { char name[64]; Tok *clause; int nclause; Tok *sub; int nsub; int *sublvl; int level, strong, key; } TypeDef;
/* strong types (13.18.58, STRONG; cobol ISSUES-80): each strongly-typed
 * group -- the entry using the type, and each group inside it -- gets a
 * marker token carrying a key; the same key is the same type */
static char (*g_strong_key)[80]; static int g_nstrong_key, g_strong_cap;
static int strong_key(const char *k)
{
    for (int i = 0; i < g_nstrong_key; i++) if (!strcmp(g_strong_key[i], k)) return i;
    if (g_nstrong_key == g_strong_cap) { g_strong_cap = g_strong_cap ? g_strong_cap * 2 : 16; g_strong_key = realloc(g_strong_key, (size_t)g_strong_cap * sizeof *g_strong_key); }
    snprintf(g_strong_key[g_nstrong_key], sizeof g_strong_key[0], "%s", k);
    return g_nstrong_key++;
}

/* Concatenation expressions (2002 and 2023 8.8.3): literal & literal ...
 * is one literal of the operands' class (general rule 3), so the text is
 * joined here, once COPY and REPLACE are done, before anything parses it.
 * SPACE, ZERO and QUOTE take the other operand's class (rule 1a; both
 * figurative, alphanumeric).  HIGH-VALUE and LOW-VALUE are characters of
 * the program's collating sequence, not known yet: not implemented. */
static int concat_fig(const Tok *t)
{
    if (t->kind != T_WORD) return 0;
    if (!strcmp(t->s, "space") || !strcmp(t->s, "spaces")) return ' ';
    if (!strcmp(t->s, "zero") || !strcmp(t->s, "zeros") || !strcmp(t->s, "zeroes")) return '0';
    if (!strcmp(t->s, "quote") || !strcmp(t->s, "quotes")) return '"';
    if (!strncmp(t->s, "high-value", 10) || !strncmp(t->s, "low-value", 9))
        die_at(t->line, "%s as an operand of & is not implemented (its character is the collating sequence's)", t->orig ? t->orig : t->s);
    return 0;
}
static int concat_opnd(const Tok *t) { return t->kind == T_STR || concat_fig(t); }
static void join_concat(void)
{
    int w = 0, any = 0;
    for (int r = 0; r < g_ntok && !any; r++) if (g_tok[r].kind == T_OP && !strcmp(g_tok[r].s, "&")) any = 1;
    if (!any) return;
    int *map = xmalloc((size_t)(g_ntok + 1) * sizeof *map);      /* old position -> new, for the >>TURNs */
    for (int r = 0; r < g_ntok; r++) {
        Tok *t = &g_tok[r];
        map[r] = w;
        if (!(t->kind == T_OP && !strcmp(t->s, "&"))) { g_tok[w++] = *t; continue; }
        if (g_std < 2002) die_at(t->line, "the concatenation expression (&) is COBOL 2002; compile with -std=2002");
        if ((w > 1 && is_word(&g_tok[w - 2], "all")) || (r + 1 < g_ntok && is_word(&g_tok[r + 1], "all")))
            die_at(t->line, "a figurative constant with ALL is no operand of & (2023 8.8.3.2 rule 1)");
        if (!w || !concat_opnd(&g_tok[w - 1]) || r + 1 >= g_ntok || !concat_opnd(&g_tok[r + 1]))
            die_at(t->line, "& joins two literals (2023 8.8.3)");
        Tok a = g_tok[w - 1], b = g_tok[r + 1];
        int nat, bl;
        if (a.kind == T_STR && b.kind == T_STR) {
            if (a.nat != b.nat || a.boolv != b.boolv) die_at(t->line, "the operands of & are of one class: alphanumeric, national or boolean (2023 8.8.3.2 rule 1)");
            nat = a.nat; bl = a.boolv;
        } else if (a.kind == T_STR) { nat = a.nat; bl = a.boolv; }
        else if (b.kind == T_STR) { nat = b.nat; bl = b.boolv; }
        else nat = bl = 0;
        /* each operand's bytes in the result's class */
        unsigned char *buf = xmalloc((size_t)(a.len + b.len) * 2 + 4); int n = 0;
        const Tok *ops[2] = { &a, &b };
        for (int k = 0; k < 2; k++) {
            const Tok *o = ops[k];
            if (o->kind == T_STR) { memcpy(buf + n, o->s, (size_t)o->len); n += o->len; continue; }
            int ch = concat_fig(o);
            if (bl && ch != '0') die_at(t->line, "only ZERO stands for a boolean character in a concatenation");
            if (nat) { buf[n++] = 0; buf[n++] = (unsigned char)ch; }
            else buf[n++] = (unsigned char)ch;
        }
        buf[n] = 0;
        int pos = nat ? n / 2 : n;
        if (pos > 8191) die_at(t->line, "a concatenation of %d positions, more than 8,191 (2023 8.8.3.2 rules 2-4)", pos);
        if (pos > 160 && g_std < 2014) bp(BP_E20_LONG_LITERAL, t->line);   /* 2014 allows 8,191 */
        Tok *m = &g_tok[w - 1];
        if (m->kind != T_STR) { *m = b; m->line = a.line; m->file = a.file; m->after_comma = a.after_comma; }
        m->kind = T_STR; m->s = (char *)buf; m->len = n; m->nat = (unsigned char)nat; m->boolv = (unsigned char)bl; m->orig = NULL;
        map[r + 1] = w;
        r++;
    }
    for (int d = 0; d < g_ndir; d++) g_dir[d].pos = g_dir[d].pos < g_ntok ? map[g_dir[d].pos] : w;
    free(map);
    g_ntok = w;
}

static const char *strong_name(int key) { return g_strong_key[key]; }
static int g_type_recording_strong;     /* recording a STRONG type: its TYPE clauses may name strong types */
static TypeDef *g_types; static int g_ntypes, g_typecap;
static Tok *g_xt; static int g_nxt, g_xtcap;
static void xt_push(const Tok *t)
{
    if (g_nxt == g_xtcap) { g_xtcap = g_xtcap ? g_xtcap * 2 : 1024; g_xt = realloc(g_xt, (size_t)g_xtcap * sizeof *g_xt); }
    g_xt[g_nxt++] = *t;
}
static int tok_is(const Tok *t, const char *w) { return t->kind == T_WORD && !strcmp(t->s, w); }
static int tok_level(const Tok *t)
{
    if (t->kind != T_NUM || strlen(t->s) > 2) return -1;
    for (const char *k = t->s; *k; k++) if (!isdigit((unsigned char)*k)) return -1;
    return atoi(t->s);
}
static TypeDef *type_find(const char *name)
{
    for (int i = 0; i < g_ntypes; i++) if (!strcmp(g_types[i].name, name)) return &g_types[i];
    return NULL;
}
static Tok strong_tok(const Tok *like, int key)
{
    Tok t = *like; t.kind = T_WORD; t.s = "\001strong"; t.len = 7; t.orig = 0; t.strong = key + 1;
    return t;
}
static Tok level_tok(const Tok *like, int level)
{
    Tok t = *like; char b[8]; snprintf(b, sizeof b, "%02d", level);
    t.kind = T_NUM; t.s = xstrndup(b, (int)strlen(b)); t.len = (int)strlen(b); t.orig = level > 49 ? "\001xlevel" : 0;
    return t;
}
/* a subordinate's level in an expansion: the subject's level plus the
 * relative one -- past 49 when the hierarchy is deep (13.18.57.4 rule
 * 2c, 13.18.49.4 rule 2c), kept in order and clear of 66, 77, 78 and 88;
 * the parser takes such a level from an expansion only (data.h) */
#define TY_LV_OWN 100                    /* in TypeDef.sublvl: 66 and 88 themselves are 166 and 188, a relative level is under 100 */
static int xlevel(int level, int rel, int line, const char *what)
{
    int lv = level + rel;
    if (lv >= 66) lv++;
    if (lv >= 77) lv += 2;
    if (lv >= 88) lv++;
    if (lv > 99) die_at(line, "%s expands past level 99 here", what);
    return lv;
}
/* the words Report Writer's TYPE clause starts with (13.16.x TYPE) */
static int rw_type_word(const char *w)
{
    static const char *k[] = { "is", "report", "page", "control", "detail", "de", "rh", "ph", "ch", "cf", "pf", "rf", NULL };
    for (int i = 0; k[i]; i++) if (!strcmp(w, k[i])) return 1;
    return 0;
}
/* one entry's tokens [a, e] (e its period) to the output, TYPE clauses
 * expanded; the expansion's subordinate entries follow, at level + rel */
static int is_figurative(const char *w);
static int g_tg_level[64], g_tg_usage[64], g_tg_depth;   /* the open groups of the pass: level, and whether the group (or one above it) has a USAGE, SIGN or GROUP-USAGE clause (13.18.57.3 rule 5) */
static void type_group_note(const Tok *tk, int a, int e, int level)
{
    if (level == 66 || level == 88) return;
    while (g_tg_depth && g_tg_level[g_tg_depth - 1] >= level) g_tg_depth--;
    int above = g_tg_depth ? g_tg_usage[g_tg_depth - 1] : 0, own = 0;
    for (int k = a + 2; k < e; k++)
        if (tok_is(&tk[k], "usage") || tok_is(&tk[k], "sign") || tok_is(&tk[k], "group-usage") || tok_is(&tk[k], "comp") || tok_is(&tk[k], "comp-5") || tok_is(&tk[k], "binary") ||
            tok_is(&tk[k], "packed-decimal") || tok_is(&tk[k], "comp-3") || tok_is(&tk[k], "display") || tok_is(&tk[k], "national") || tok_is(&tk[k], "bit")) own = 1;
    if (g_tg_depth < 64) { g_tg_level[g_tg_depth] = level; g_tg_usage[g_tg_depth] = above || own; g_tg_depth++; }
}
static void type_emit_entry(const Tok *tk, int a, int e, int level)
{
    /* the TYPE clause, if any: its type and its tokens [ti, tj] */
    TypeDef *used = NULL; int ti = -1, tj = -1;
    /* the groups this entry is under (rule 5 asks about them) */
    int tg_above = 0;
    { int d = g_tg_depth; while (d && g_tg_level[d - 1] >= level) d--; tg_above = d ? g_tg_usage[d - 1] : 0; }
    for (int i = a + 2; i < e; i++) {
        if (!tok_is(&tk[i], "type") || i + 1 >= e) continue;
        int j = i + 1;
        if (tok_is(&tk[j], "to") && j + 1 < e) j++;
        TypeDef *ty = tk[j].kind == T_WORD ? type_find(tk[j].s) : NULL;
        if (!ty && tk[j].kind == T_WORD && (j > i + 1 || !rw_type_word(tk[j].s)))
            /* TYPE TO, or a TYPE that is not Report Writer's: a type-name
             * declared before this entry -- a type does not refer to itself
             * or to one declared later (13.18.58.3 rule 2; ISSUES-94) */
            die_at(tk[j].line, "'%s' is not a type declared before this entry (TYPEDEF)", tk[j].s);
        if (!ty) continue;
        if (used) die_at(tk[i].line, "two TYPE clauses in one entry");
        used = ty; ti = i; tj = j;
    }
    if (!used) { for (int i = a; i <= e; i++) xt_push(&tk[i]); return; }
    if (tg_above && level != 1 && level != 77)
        die_at(tk[ti].line, "TYPE %s: a group above this entry has a GROUP-USAGE, SIGN or USAGE clause (2023 13.18.57.3 rule 5)", used->name);
    /* not followed by a subordinate or level 88 entry (rule 2): the type's
     * own subordinates follow, and a VALUE on the subject leaves the type's
     * subordinate VALUEs out (13.18.57.4 rule 3) */
    if (tk[e].kind == T_PERIOD) {
        int nl = tok_level(&tk[e + 1]);
        if (nl == 88 || (nl > level && nl < 66)) die_at(tk[e + 1].line, "an entry with a TYPE clause is not followed by a subordinate or level 88 entry (2023 13.18.57.3 rule 2)");
    }
    int subject_value = 0;
    for (int i = a + 2; i < e; i++) if (tok_is(&tk[i], "value") || tok_is(&tk[i], "values")) subject_value = 1;
    /* the level and the name, then the type's clauses, then the entry's
     * own: where both say the same (VALUE), the entry's comes later and
     * is the one used (13.18.57.4 rule 3; cobol ISSUES-94 B9) */
    xt_push(&tk[a]); xt_push(&tk[a + 1]);
    if (used->strong) {
        /* a strong type at level 01, or inside a strong type (13.18.57.3 rule 6) */
        if (level != 1 && !g_type_recording_strong)
            die_at(tk[ti].line, "the strong type '%s' is used only at level 01 or inside a strong type (2023 13.18.57.3 rule 6)", used->name);
        Tok m = strong_tok(&tk[ti], used->key); xt_push(&m);
    }
    if (used->nsub && level != 1 && level != 77) {
        /* a group type is aligned as a level 1 item (rule 2d; B10) */
        Tok m = tk[ti]; m.kind = T_WORD; m.s = "\001lvl1"; m.len = 5; m.orig = 0; xt_push(&m);
    }
    for (int k = 0; k < used->nclause; k++) xt_push(&used->clause[k]);
    for (int i = a + 2; i <= e; i++) if (i < ti || i > tj) xt_push(&tk[i]);
    if (level == 77 && used->nsub) die_at(tk[a].line, "a level 77 item takes an elementary type (2023 13.18.57.3 rule 7)");
    int sublv = 0;
    for (int k = 0; k < used->nsub; k++) {
        if (used->sublvl[k] >= 0) {
            char what[80]; snprintf(what, sizeof what, "the type '%s'", used->name);
            int lv = used->sublvl[k] >= TY_LV_OWN ? used->sublvl[k] - TY_LV_OWN : xlevel(level, used->sublvl[k], tk[a].line, what);
            sublv = used->sublvl[k];
            Tok lt = level_tok(&used->sub[k], lv); xt_push(&lt);
        } else if (subject_value && sublv != TY_LV_OWN + 88 && (tok_is(&used->sub[k], "value") || tok_is(&used->sub[k], "values"))) {
            /* the subordinate's VALUE: skipped, with its operands */
            while (k + 1 < used->nsub) {
                const Tok *n = &used->sub[k + 1];
                if (n->kind == T_STR || n->kind == T_NUM || tok_is(n, "is") || tok_is(n, "are") || tok_is(n, "through") || tok_is(n, "thru") ||
                    (n->kind == T_WORD && (is_figurative(n->s) || tok_is(n, "all")))) k++;
                else break;
            }
        } else xt_push(&used->sub[k]);
    }
}

/* ---- SAME AS (2023 13.18.49) ----------------------------------------
 * "as though the data description identified by data-name-1 had been
 * coded in place of the SAME AS clause", without its level, name,
 * CONSTANT RECORD, EXTERNAL, GLOBAL, REDEFINES and SELECT WHEN clauses,
 * its subordinates following with their levels adjusted (general rules
 * 1-2): expanded here, over the tokens, as TYPE is.  Every entry the
 * pass emits is recorded by name and position in the output; the
 * reference is to the latest entry of that name before the subject. */
typedef struct { char name[64]; int level, at, occurs_above; } SameEntry;   /* at: the level token's position in g_xt */
static SameEntry *g_sameas; static int g_nsameas, g_sameascap;
static int g_same_stack[64], g_same_occ[64], g_same_depth;   /* the open groups' levels, and whether an OCCURS is in force at each */
static void same_record(const char *name, int level, int at, int occurs)
{
    /* the open groups: those at or above this level are closed */
    while (g_same_depth && g_same_stack[g_same_depth - 1] >= level) g_same_depth--;
    int above = g_same_depth ? g_same_occ[g_same_depth - 1] : 0;
    if (g_nsameas == g_sameascap) { g_sameascap = g_sameascap ? g_sameascap * 2 : 64; g_sameas = realloc(g_sameas, (size_t)g_sameascap * sizeof *g_sameas); }
    snprintf(g_sameas[g_nsameas].name, sizeof g_sameas[0].name, "%s", name);
    g_sameas[g_nsameas].level = level; g_sameas[g_nsameas].at = at; g_sameas[g_nsameas].occurs_above = above;
    g_nsameas++;
    if (g_same_depth < 64) { g_same_stack[g_same_depth] = level; g_same_occ[g_same_depth] = above || occurs; g_same_depth++; }
}
static SameEntry *same_find(const char *name)
{
    for (int i = g_nsameas - 1; i >= 0; i--) if (!strcmp(g_sameas[i].name, name)) return &g_sameas[i];
    return NULL;
}
/* the entry [a, e] has a SAME AS clause at [si, si+2]: emit it expanded */
static void same_emit_entry(const Tok *tk, int a, int e, int level, int si)
{
    const Tok *nm = &tk[si + 2];
    if (nm->kind != T_WORD) die_at(tk[si].line, "SAME AS takes a data-name");
    SameEntry *x = same_find(nm->s);
    if (!x) die_at(nm->line, "SAME AS %s: no such entry before this one (2023 13.18.49)", nm->s);
    if (x->occurs_above) die_at(nm->line, "SAME AS %s: it is subject to an OCCURS clause (2023 13.18.49.3 rule 1)", nm->s);
    /* its clauses [c0, c1) and its subordinates [s0, s1), in the output so far */
    int c0 = x->at + 2, c1 = c0;
    while (c1 < g_nxt && g_xt[c1].kind != T_PERIOD) c1++;
    int s0 = c1 + 1, s1 = s0;
    while (s1 < g_nxt) {
        int sl = tok_level(&g_xt[s1]);
        if (sl < 0 || sl == 66 || sl == 77 || (sl != 88 && sl <= x->level)) break;
        int se = s1; while (se < g_nxt && g_xt[se].kind != T_PERIOD) se++;
        s1 = se + 1;
    }
    int group = 0;
    for (int k = s0; k < s1; k++) if (tok_level(&g_xt[k]) >= 1 && tok_level(&g_xt[k]) < 66 && (k == s0 || g_xt[k - 1].kind == T_PERIOD)) group = 1;
    if (group && x->level != 1) die_at(nm->line, "SAME AS %s: an elementary item, or a group at level 01 (2023 13.18.49.3 rule 7)", nm->s);
    if (group && level == 77) die_at(nm->line, "SAME AS %s: a level 77 item takes an elementary item's description (2023 13.18.49.3 rule 8)", nm->s);
    for (int k = c0; k < c1; k++) if (tok_is(&g_xt[k], "occurs")) die_at(nm->line, "SAME AS %s: its description has an OCCURS clause (2023 13.18.49.3 rule 5)", nm->s);
    for (int k = c0; k + 1 < c1; k++) if (tok_is(&g_xt[k], "constant") && tok_is(&g_xt[k + 1], "record")) die_at(nm->line, "SAME AS %s: its description has a CONSTANT RECORD clause (2023 13.18.49.3 rule 10)", nm->s);
    for (int k = c0; k < c1; k++) if (tok_is(&g_xt[k], "same") && k + 1 < c1 && tok_is(&g_xt[k + 1], "as")) die_at(nm->line, "internal: SAME AS %s: its description still holds a SAME AS clause", nm->s);
    /* the subject: level, name, the referenced clauses (less the excluded
     * ones), its own other clauses, the period */
    xt_push(&tk[a]); xt_push(&tk[a + 1]);
    if (group && level != 1 && level != 77) { Tok m = tk[si]; m.kind = T_WORD; m.s = "\001lvl1"; m.len = 5; m.orig = 0; xt_push(&m); }
    for (int k = c0; k < c1; k++) {
        Tok *c = &g_xt[k];
        if (tok_is(c, "is") && k + 1 < c1 && (tok_is(&g_xt[k + 1], "external") || tok_is(&g_xt[k + 1], "global"))) continue;
        if (tok_is(c, "external") || tok_is(c, "global")) {
            if (k + 1 < c1 && tok_is(&g_xt[k + 1], "as")) k += 2;       /* EXTERNAL AS literal */
            continue;
        }
        if (tok_is(c, "redefines")) { k++; continue; }
        if (tok_is(c, "select") && k + 1 < c1 && tok_is(&g_xt[k + 1], "when")) {
            /* SELECT WHEN {condition-name | OTHER} */
            k += 2; continue;
        }
        if (tok_is(c, "constant") && k + 1 < c1 && tok_is(&g_xt[k + 1], "record")) { k++; continue; }
        xt_push(c);
    }
    for (int i = a + 2; i <= e; i++) if (i < si || i > si + 2) xt_push(&tk[i]);
    /* its subordinates, their levels relative to the referenced entry's */
    char what[80]; snprintf(what, sizeof what, "SAME AS %s", nm->s);
    for (int k = s0; k < s1; k++) {
        int sl = tok_level(&g_xt[k]);
        if (sl >= 1 && (k == s0 || g_xt[k - 1].kind == T_PERIOD)) {
            Tok lt = level_tok(&g_xt[k], sl == 88 ? 88 : xlevel(level, sl - x->level, tk[a].line, what));
            xt_push(&lt);
        } else xt_push(&g_xt[k]);
    }
}
static int entry_same_at(const Tok *tk, int a, int e)
{
    for (int i = a + 2; i < e; i++) if (tok_is(&tk[i], "same") && i + 2 < e && tok_is(&tk[i + 1], "as")) return i;
    return -1;
}
static void expand_types(void)
{
    if (g_std < 2002) return;
    int any = 0;
    for (int i = 0; i < g_ntok; i++)
        if (tok_is(&g_tok[i], "typedef") || (tok_is(&g_tok[i], "type") && i + 1 < g_ntok && tok_is(&g_tok[i + 1], "to")) ||
            (tok_is(&g_tok[i], "same") && i + 1 < g_ntok && tok_is(&g_tok[i + 1], "as"))) { any = 1; break; }
    if (!any) return;
    int *map = xmalloc((size_t)(g_ntok + 1) * sizeof *map);
    g_nxt = 0; g_ntypes = 0; g_nsameas = 0; g_same_depth = 0;
    int in_data = 0;
    for (int i = 0; i < g_ntok; ) {
        Tok *t = &g_tok[i];
        if (tok_is(t, "data") && i + 1 < g_ntok && tok_is(&g_tok[i + 1], "division")) in_data = 1;
        if (tok_is(t, "procedure") && i + 1 < g_ntok && tok_is(&g_tok[i + 1], "division")) in_data = 0;
        int lv = tok_level(t);
        int at_entry = in_data && lv >= 1 && i > 0 && g_tok[i - 1].kind == T_PERIOD && i + 1 < g_ntok;
        if (!at_entry) { map[i] = g_nxt; xt_push(t); i++; continue; }
        int e = i; while (e < g_ntok && g_tok[e].kind != T_PERIOD && g_tok[e].kind != T_EOF) e++;
        int td = -1;
        for (int k = i + 1; k < e; k++) if (tok_is(&g_tok[k], "typedef")) td = k;
        if (td < 0) {
            for (int k = i; k <= e && k < g_ntok; k++) map[k] = g_nxt;
            int at = g_nxt, si = entry_same_at(g_tok, i, e);
            if (si >= 0) {
                /* SAME AS: not followed by a subordinate or 88 entry (13.18.49.3 rule 2) */
                int j = e + 1, nl = j < g_ntok && g_tok[e].kind == T_PERIOD ? tok_level(&g_tok[j]) : -1;
                if (nl == 88 || (nl > lv && nl < 66)) die_at(g_tok[j].line, "an entry with SAME AS is not followed by a subordinate or level 88 entry (2023 13.18.49.3 rule 2)");
                same_emit_entry(g_tok, i, e, lv, si);
            } else type_emit_entry(g_tok, i, e, lv);
            type_group_note(g_tok, i, e, lv);
            if (lv != 66 && lv != 88 && g_tok[i + 1].kind == T_WORD) {
                int occ = 0;
                for (int k = i + 2; k < e; k++) occ |= tok_is(&g_tok[k], "occurs");
                same_record(g_tok[i + 1].s, lv, at, occ);
            }
            i = e + 1;
            continue;
        }
        /* a type declaration: recorded, not emitted */
        int strong = td + 1 < e && tok_is(&g_tok[td + 1], "strong");
        if (g_tok[i + 1].kind != T_WORD) die_at(t->line, "a TYPEDEF entry needs a name");
        if (!(td == i + 2 || (td == i + 3 && tok_is(&g_tok[i + 2], "is"))))
            die_at(g_tok[td].line, "'%s': TYPEDEF comes immediately after the data-name (2023 13.16.3 rule 4)", g_tok[i + 1].s);
        if (lv != 1 && lv != 77) die_at(t->line, "a type declaration here is a level 01 or 77 entry");
        for (int k = i; k + 1 < e; k++) if (tok_is(&g_tok[k], "constant") && tok_is(&g_tok[k + 1], "record")) die_at(t->line, "'%s': TYPEDEF and CONSTANT RECORD cannot be in the same entry (2023 13.16.3 rule 13)", g_tok[i + 1].s);
        if (g_ntypes == g_typecap) { g_typecap = g_typecap ? g_typecap * 2 : 16; g_types = realloc(g_types, (size_t)g_typecap * sizeof *g_types); }
        TypeDef *ty = &g_types[g_ntypes]; memset(ty, 0, sizeof *ty);
        snprintf(ty->name, sizeof ty->name, "%s", g_tok[i + 1].s);
        ty->level = lv; ty->strong = strong;
        if (strong) ty->key = strong_key(ty->name);
        g_type_recording_strong = strong;
        /* its own clauses, TYPE clauses expanded, without TYPEDEF, IS
         * before it, and GLOBAL */
        int save = g_nxt;
        type_emit_entry(g_tok, i, e, lv);
        int n = g_nxt - save;
        ty->clause = xmalloc((size_t)(n + 1) * sizeof *ty->clause);
        for (int k = save + 2; k < g_nxt - 1; k++) {           /* past the level and name, before the period */
            Tok *c = &g_xt[k];
            if (tok_is(c, "typedef") || tok_is(c, "global") || (strong && tok_is(c, "strong"))) continue;
            if (tok_is(c, "is") && k + 1 < g_nxt && tok_is(&g_xt[k + 1], "typedef")) continue;
            ty->clause[ty->nclause++] = *c;
        }
        /* a TYPE clause inside a type: its subordinates follow, already emitted after the period */
        int tail = g_nxt;
        for (int k = save; k < g_nxt; k++) if (g_xt[k].kind == T_PERIOD) { tail = k + 1; break; }
        /* the subordinate entries: to the next entry at this level or above */
        int j = e + 1, subst = tail;              /* a TYPE clause's expansion is its first subordinates */
        while (j < g_ntok) {
            int sl = tok_level(&g_tok[j]);
            if (sl < 0 || g_tok[j - 1].kind != T_PERIOD) break;
            if (sl != 66 && sl != 88 && sl <= lv) break;
            if (sl == 77) break;
            int se = j; while (se < g_ntok && g_tok[se].kind != T_PERIOD && g_tok[se].kind != T_EOF) se++;
            type_emit_entry(g_tok, j, se, sl);
            j = se + 1;
        }
        int ns = g_nxt - subst;
        ty->sub = xmalloc((size_t)(ns + 1) * sizeof *ty->sub); ty->sublvl = xmalloc((size_t)(ns + 1) * sizeof *ty->sublvl);
        for (int k = 0; k < ns; k++) {
            Tok *c = &g_xt[subst + k];
            ty->sub[ty->nsub] = *c;
            /* a level-number opens each subordinate entry: made relative */
            int at = (subst + k == subst) || g_xt[subst + k - 1].kind == T_PERIOD;
            int l2 = at ? tok_level(c) : -1;
            ty->sublvl[ty->nsub] = l2 < 0 ? -1 : (l2 == 66 || l2 == 88) ? TY_LV_OWN + l2 : l2 - lv;
            ty->nsub++;
        }
        /* the levels by their rank, 1, 2, 3 ...: the same hierarchy, and a type
         * of types of types does not run out of numbers (cobol ISSUES-183) */
        int rank[TY_LV_OWN] = { 0 }, nrank = 0;
        for (int k = 0; k < ty->nsub; k++) if (ty->sublvl[k] >= 0 && ty->sublvl[k] < TY_LV_OWN) rank[ty->sublvl[k]] = 1;
        for (int k = 0; k < TY_LV_OWN; k++) if (rank[k]) rank[k] = ++nrank;
        for (int k = 0; k < ty->nsub; k++) if (ty->sublvl[k] >= 0 && ty->sublvl[k] < TY_LV_OWN) ty->sublvl[k] = rank[ty->sublvl[k]];
        g_type_recording_strong = 0;
        if (strong && !ns) die_at(t->line, "TYPEDEF STRONG: '%s' is not a group (2023 13.18.58.3 rule 1)", ty->name);
        if (strong) {
            /* each subordinate group of a strong type is strong too: a marker,
             * keyed type#n, after its level and name */
            Tok *ns2 = xmalloc((size_t)(ty->nsub * 2 + 1) * sizeof *ns2); int *nl2 = xmalloc((size_t)(ty->nsub * 2 + 1) * sizeof *nl2);
            int m = 0, gn = 0;
            for (int k = 0; k < ty->nsub; k++) {
                ns2[m] = ty->sub[k]; nl2[m] = ty->sublvl[k]; m++;
                if (ty->sublvl[k] >= 0 && ty->sublvl[k] < TY_LV_OWN && k + 1 < ty->nsub) {
                    int e2 = k; while (e2 < ty->nsub && ty->sub[e2].kind != T_PERIOD) e2++;
                    int nextlv = -1;
                    for (int q = e2 + 1; q < ty->nsub; q++) if (ty->sublvl[q] >= 0) { nextlv = ty->sublvl[q]; break; }
                    int already = 0;
                    for (int q = k + 1; q < e2; q++) if (ty->sub[q].strong) already = 1;
                    if (nextlv > ty->sublvl[k] && nextlv < TY_LV_OWN && !already && k + 1 < e2) {
                        char key[80]; snprintf(key, sizeof key, "%s#%d", ty->name, ++gn);
                        ns2[m] = ty->sub[k + 1]; nl2[m] = -1; m++;         /* the name */
                        ns2[m] = strong_tok(&ty->sub[k], strong_key(key)); nl2[m] = -1; m++;
                        k++;
                    }
                }
            }
            ty->sub = ns2; ty->sublvl = nl2; ty->nsub = m;
        }
        g_nxt = save;                                   /* no storage: nothing of it stays */
        g_ntypes++;
        for (int k = i; k < j; k++) map[k] = g_nxt;
        i = j;
    }
    map[g_ntok] = g_nxt;
    for (int d = 0; d < g_ndir; d++) g_dir[d].pos = g_dir[d].pos <= g_ntok ? map[g_dir[d].pos] : g_nxt;
    free(g_tok); g_tok = g_xt; g_ntok = g_nxt; g_tcap = g_xtcap;
    g_xt = NULL; g_nxt = g_xtcap = 0;
    free(map);
}

static void tokenize(void)
{
    g_tok_file = g_file;
    strip_comment_entries(g_lines, g_nlines);
    {
        SrcLine *tl; int tn;
        text_manipulation(g_lines, g_nlines, &tl, &tn, 1);
        tokenize_lines(tl, tn);
    }
    expand_sql_includes();
    {
        int w = 0;
        /* Debugging lines (D in column 7) are compiled under WITH DEBUGGING
         * MODE and are comments otherwise (X3.23-1985 VI-10, SOURCE-COMPUTER
         * rules 4-5).  The clause is found here, before parsing, because it
         * decides which tokens exist, and is taken for the whole source file:
         * exact for one program and the programs nested in it. */
        int mode = 0, last = -1;
        for (int r = 0; r + 1 < g_ntok; r++)
            if (!g_tok[r].dbg && is_word(&g_tok[r], "debugging") && is_word(&g_tok[r + 1], "mode")) {
                if (g_std >= 2014) die_at(g_tok[r].line, "WITH DEBUGGING MODE was removed from COBOL 2014 (2014 Annex E.2 item 19); compile with -std=2002 for it");
                mode = 1; bp(BP_O12_DEBUG_LINES, g_tok[r].line);
            }
        for (int r = 0; r < g_ntok; r++) {
            if (g_tok[r].dbg && g_std >= 2014) die_at(g_tok[r].line, "debugging lines (D in the indicator area) were removed from COBOL 2014 (2014 Annex E.2 item 19); compile with -std=2002 for them");
            if (g_tok[r].dbg && g_tok[r].line != last) { last = g_tok[r].line; if (!mode) bp(BP_O12_DEBUG_LINES, last); }
            if (g_tok[r].kind == T_DIR) {
                /* a >>TURN: the parser applies it on reaching this point */
                if (g_ndir == g_dircap) { g_dircap = g_dircap ? 2 * g_dircap : 16; g_dir = realloc(g_dir, (size_t)g_dircap * sizeof *g_dir); }
                g_dir[g_ndir].pos = w; g_dir[g_ndir].tok = g_tok[r]; g_ndir++;
                continue;
            }
            if (mode || !g_tok[r].dbg) g_tok[w++] = g_tok[r];
        }
        g_ntok = w;
    }
    apply_decimal_point();
    join_concat();
    push_tok(T_EOF, g_nlines ? g_lines[g_nlines - 1].line : 1, "", 0);
}
