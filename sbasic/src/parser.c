#include "parser.h"
#include "fileio.h"
#include "builtin.h"
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

/* Forward declarations */
static expr_t *parse_expr(parser_t *p);
static int room_for(parser_t *p, int n);
static stmt_t *parse_stmt(parser_t *p);
static stmt_t *parse_print_file(parser_t *p);
static stmt_t *parse_input_file(parser_t *p);

lex_note_t *parser_notes;
int parser_nnotes;

/* what the lexer could not read, as the parser's error: the cause of
 * whatever else is wrong there */
static int lexer_error(parser_t *p) {
    if (p->error == ERR_NONE && p->lex.err) {
        p->error = (error_t)p->lex.err;
        p->error_line = p->lex.err_line;
        strcpy(p->error_detail, p->lex.err_detail);
    }
    return p->error != ERR_NONE;
}

static void parser_error(parser_t *p, error_t err) {
    if (!lexer_error(p)) {
        p->error = err;
        p->error_line = lexer_peek(&p->lex)->line;
        p->error_detail[0] = '\0';
    }
}

static int is_record_name(parser_t *p, const char *name);
static void record_note(parser_t *p, const char *name);

/* name without its type's suffix */
static void bare_name(const char *name, char *key) {
    if (!ast_name_bare(name, key)) ast_name_copy(key, name);
}

static char type_suffix(int type) {
    return type == VAL_INTEGER ? '%' : type == VAL_LONG ? '&' : type == VAL_DOUBLE ? '#' :
           type == VAL_STRING ? '$' : 0;
}

static decl_t *decl_add(parser_t *p, const char *key, const char *name, int type, int array) {
    decl_t *d;
    if (p->ndecls == p->capdecls) {
        int cap = p->capdecls ? p->capdecls * 2 : 64;
        d = realloc(p->decls, (size_t)cap * sizeof *d);
        if (!d) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
        p->decls = d;
        p->capdecls = cap;
    }
    d = &p->decls[p->ndecls++];
    ast_name_copy(d->key, key);
    ast_name_copy(d->name, name);
    d->type = (signed char)type;
    d->array = (unsigned char)array;
    d->shared = d->as = d->constant = d->rec = 0;
    d->alone = 1;
    return d;
}

/* the declaration name t is here, or NULL: the last of its name, its
 * own procedure's or one every procedure sees.  *other: it has a suffix
 * that is not its declaration's type */
static const decl_t *decl_find(const parser_t *p, const token_t *t, int array, int *other) {
    char key[64];
    int type = t->suffix ? (int)type_from_suffix(t->suffix) : -1;
    *other = 0;
    bare_name(t->text, key);
    for (int i = p->ndecls - 1; i >= 0; i--) {
        const decl_t *d = &p->decls[i];
        int kind = d->array == 2 || d->array == array;
        if (d->key[0] != key[0] || strcmp(d->key, key) != 0 || (i < p->scope && !d->shared)) continue;
        if (!t->suffix ? kind && d->alone : kind && d->type == type) return d;
        if (t->suffix && d->as && (d->rec || (d->type >= 0 && d->type != type))) *other = 1;
    }
    return NULL;
}

/* the main program's own declaration of t, which SHARED names */
static const decl_t *decl_main(const parser_t *p, const token_t *t, int array) {
    char key[64];
    bare_name(t->text, key);
    for (int i = p->scope - 1; i >= 0; i--)
        if (p->decls[i].as && p->decls[i].array == array && strcmp(p->decls[i].key, key) == 0)
            return &p->decls[i];
    return NULL;
}

/* t declared AS type (VAL_RECORD: a TYPE), or a CONST of it (-1: not
 * known): t its name in the tree.  A word of the language keeps its
 * spelling: TIME with a $ would be TIME$ */
static decl_t *decl_as(parser_t *p, token_t *t, int type, int array) {
    char key[64], name[68];
    decl_t *d;
    int rec = type == VAL_RECORD;
    bare_name(t->text, key);
    snprintf(name, sizeof name, "%.62s", key);
    if (rec) type = -1;
    if (type_suffix(type)) snprintf(name, sizeof name, "%.62s%c", key, type_suffix(type));
    if (type < 0 || builtin_bare(key) || builtin_exists(key) || word_reserved(key) ||
        builtin_bare(name) || builtin_exists(name) || word_reserved(name)) {
        ast_name_copy(name, t->text);
        type = -1;
    }
    if (!(d = decl_add(p, key, name, type, array))) return NULL;
    d->as = 1;
    d->rec = (unsigned char)rec;
    ast_name_copy(t->text, name);
    t->suffix = 0;
    return d;
}

/* a variable's, an array's or a FUNCTION's name t as QuickBASIC reads it
 * here: its declaration's; with no suffix (and no !) and none declared,
 * the DEFtype's in force (an FN's, by the letter after FN) -- not a
 * builtin's, nor a record's */
static void canon_name(parser_t *p, token_t *t, int array) {
    size_t n = strlen(t->text);
    int letter, other;
    char c;
    const decl_t *d;
    p->was_const = 0;
    if (!n || is_record_name(p, t->text)) return;
    if (p->ndecls) {
        if ((d = decl_find(p, t, array, &other))) {
            if (!t->suffix && lexer_check(&p->lex, TOK_LPAREN) && builtin_exists(t->text)) return;
            ast_name_copy(t->text, d->name);
            p->was_const = d->constant;
            return;
        }
        if (t->suffix == '!') {         /* (the tree's f! is F, which is FUNCTION f% too) */
            char key[64];
            bare_name(t->text, key);
            for (int i = 0; i < p->ndecls; i++)
                if (p->decls[i].array == 2 && strcmp(p->decls[i].key, key) == 0) other = 1;
        }
        if (other) lexer_note(&p->lex, "type-suffix", "%s, whose declaration gives it another type", t->text);
    }
    if (t->suffix || n > 60 ||
        (lexer_check(&p->lex, TOK_LPAREN) ? builtin_exists(t->text) : builtin_bare(t->text)) ||
        strcmp(t->text, "ERR") == 0 || strcmp(t->text, "ERL") == 0 ||
        strcmp(t->text, "LBOUND") == 0 || strcmp(t->text, "UBOUND") == 0)  /* (eval's own, no builtin's) */
        return;
    letter = strncmp(t->text, "FN", 2) == 0 && t->text[2] ? t->text[2] : t->text[0];
    if (letter < 'A' || letter > 'Z' || !(c = type_suffix(p->deftype[letter - 'A']))) return;
    t->text[n] = c;
    t->text[n + 1] = '\0';
    t->suffix = c;
}

static void canon_tok(parser_t *p, token_t *t) {
    int array = p->array_word || lexer_check(&p->lex, TOK_LPAREN);
    p->array_word = 0;
    canon_name(p, t, array);
}

/* name, of type in the tree, as a name no program can write: for a
 * procedure's own where one it sees has that very name */
static void own_spelling(char *name, const char *key, int type) {
    char c = type_suffix(type);
    snprintf(name, 64, c ? "%.60s.%c" : "%.60s.", key, c);
}

/* t, a procedure's own with no AS: a parameter, a STATIC, a DIM.  It
 * hides what is shared of its name, and only as it is written: with
 * CONST a = 5, a parameter a% is another variable, and a still 5 -- of
 * the same type, so under a name no program can write */
static void decl_own(parser_t *p, token_t *t, int array) {
    char key[64], name[64];
    int alone = !t->suffix, other, letter;
    const decl_t *d;
    decl_t *own;
    bare_name(t->text, key);
    letter = key[0];
    if (alone) {
        int type = letter >= 'A' && letter <= 'Z' && !builtin_bare(key) ? (int)p->deftype[letter - 'A'] : VAL_SINGLE;
        snprintf(name, sizeof name, "%.62s", key);
        if (type_suffix(type)) snprintf(name, sizeof name, "%.61s%c", key, type_suffix(type));
        own = decl_add(p, key, name, type, array);
    } else {
        ast_name_copy(name, t->text);
        if ((d = decl_find(p, t, array, &other)) && d->as && strlen(key) < 61)
            own_spelling(name, key, type_from_suffix(t->suffix));
        own = decl_add(p, key, name, type_from_suffix(t->suffix), array);
        if (own) own->alone = 0;
    }
    ast_name_copy(t->text, name);
}

/* FUNCTION f$ (declared or defined with its suffix): f, written alone,
 * is it (QuickBASIC), whatever the DEFtype -- f kept as it is written */
static void func_note(parser_t *p, const token_t *t) {
    char bare[64];
    decl_t *d;
    if (!t->suffix) return;
    bare_name(t->text, bare);
    for (int i = 0; i < p->ndecls; i++)
        if (p->decls[i].array == 2 && strcmp(p->decls[i].key, bare) == 0) return;
    if ((d = decl_add(p, bare, bare, t->suffix == '!' ? VAL_SINGLE : -1, 2))) d->shared = 1;
}

static int is_func(const parser_t *p, const char *key) {
    for (int i = 0; i < p->nfuncs; i++)
        if (strcmp(p->funcs[i], key) == 0) return 1;
    return 0;
}

static void funcs_add(parser_t *p, const token_t *t) {
    char key[64];
    bare_name(t->text, key);
    if (is_func(p, key)) return;
    void *q = realloc(p->funcs, (size_t)(p->nfuncs + 1) * sizeof *p->funcs);
    if (!q) return;
    p->funcs = q;
    ast_name_copy(p->funcs[p->nfuncs++], key);
}

/* t, a parameter or a STATIC just declared (the last in decls): where it
 * hides a FUNCTION declared before it (QBasic lets it), under a name no
 * program can write */
static void hide_func(parser_t *p, token_t *t) {
    decl_t *d = p->ndecls ? &p->decls[p->ndecls - 1] : NULL;
    if (!d || d->array || d->type < 0 || strlen(d->key) > 60 || !is_func(p, d->key) ||
        (p->func_now && strcmp(p->func_now, d->key) == 0)) return;
    own_spelling(d->name, d->key, d->type);
    if (d->key[0] >= 'A' && d->key[0] <= 'Z' && p->deftype[d->key[0] - 'A'] == (val_type_t)d->type)
        d->alone = 1;                   /* (g for a parameter g!) */
    ast_name_copy(t->text, d->name);
}

/* a FUNCTION's name where it is declared or defined: its own suffix, else
 * the DEFtype's in force, whatever a DECLARE before it says */
static void func_name(parser_t *p, token_t *t) {
    size_t n = strlen(t->text);
    char c;
    funcs_add(p, t);
    if (!t->suffix && n && n <= 60 && t->text[0] >= 'A' && t->text[0] <= 'Z') {
        if ((c = type_suffix(p->deftype[t->text[0] - 'A']))) {
            t->text[n] = c;
            t->text[n + 1] = '\0';
        }
        t->suffix = c ? c : '!';
    }
    func_note(p, t);
}

/* every FUNCTION of the program's with a suffix, before it is reached:
 * its name alone is it from the text's start */
static void funcs_note(parser_t *p) {
    const char *s = p->lex.src + p->lex.pos;
    while (*s) {
        token_t t;
        size_t n = 0;
        while (*s == ' ' || *s == '\t' || isdigit((unsigned char)*s)) s++;
        if (strncasecmp(s, "FUNCTION", 8) == 0 && (s[8] == ' ' || s[8] == '\t')) {
            for (s += 8; *s == ' ' || *s == '\t'; s++) ;
            memset(&t, 0, sizeof t);
            while (n < 40 && (isalnum((unsigned char)s[n]) || s[n] == '.')) {
                t.text[n] = (char)toupper((unsigned char)s[n]);
                n++;
            }
            if (n && s[n] && strchr("%&!#$", s[n])) {
                t.suffix = s[n];
                if (s[n] != '!') t.text[n] = s[n];
                func_note(p, &t);
            }
        }
        while (*s && *s != '\n') s++;
        if (*s) s++;
    }
}

/* the name after x AS, with the suffix QBasic lets no such name have */
static void as_suffix_note(parser_t *p, const token_t *t) {
    if (t->suffix) lexer_note(&p->lex, "name", "%s AS a type: such a name has no suffix", t->text);
}

/* a name a DIM ... AS TYPE made a record */
static void record_note(parser_t *p, const char *name) {
    for (int i = 0; i < p->nrecords; i++)
        if (strcmp(p->records[i], name) == 0) return;
    if (p->nrecords < 256) ast_name_copy(p->records[p->nrecords++], name);
}

static int is_record_name(parser_t *p, const char *name) {
    for (int i = 0; i < p->nrecords; i++)
        if (strcmp(p->records[i], name) == 0) return 1;
    return 0;
}

/* name, a field written with a suffix: some TYPE has it of that type */
static void field_check(parser_t *p, const char *name, int suffix) {
    int seen = 0;
    if (!suffix) return;
    if (strrchr(name, '.')) name = strrchr(name, '.') + 1;
    for (int i = 0; i < p->nfields; i++)
        if (strcmp(p->fields[i].name, name) == 0) {
            if (p->fields[i].type == type_from_suffix((char)suffix)) return;
            seen = 1;
        }
    if (seen) lexer_note(&p->lex, "type-mismatch", "the field %s with another type's suffix", name);
}

/* rec.field, read as one name: a record's field when rec is one (then
 * rec and field set), else 0 -- the name is a name */
static int record_split(parser_t *p, const token_t *tok, char *rec, char *field) {
    const char *name = tok->text, *dot = strchr(name, '.');
    if (!dot || dot == name || (size_t)(dot - name) > 63) return 0;
    memcpy(rec, name, (size_t)(dot - name));
    rec[dot - name] = '\0';
    for (int i = 0; i < p->nrecords; i++)
        if (strcmp(p->records[i], rec) == 0) {
            bare_name(dot + 1, field);      /* (r.x% is r.x, whose TYPE types it) */
            field_check(p, field, tok->suffix);
            return 1;
        }
    return 0;
}

/* a line number as a label's name (snprintf "%d", which a program's
 * every GOTO and numbered line paid for) */
static void int_label(char *buf, int n) {
    char tmp[12];
    int i = 0;
    unsigned u = n < 0 ? 0u - (unsigned)n : (unsigned)n;
    do { tmp[i++] = (char)('0' + u % 10); u /= 10; } while (u);
    if (n < 0) *buf++ = '-';
    while (i) *buf++ = tmp[--i];
    *buf = '\0';
}

/* a field's name after a dot, its suffix dropped */
static token_t field_token(parser_t *p) {
    token_t t = lexer_next(&p->lex);
    char bare[64];
    bare_name(t.text, bare);
    field_check(p, bare, t.suffix);
    strcpy(t.text, bare);
    return t;
}

/* var's field at path (A, or A.B: the field B of var's field A, a record
 * itself), elem the element var(subscripts) it is of, or NULL */
static expr_t *field_path(const char *var, expr_t *elem, const char *path, int line) {
    for (;;) {
        const char *dot = strchr(path, '.');
        char name[64];
        expr_t *e;
        size_t n = dot ? (size_t)(dot - path) : strlen(path);
        if (n > 63) n = 63;
        memcpy(name, path, n);
        name[n] = '\0';
        e = expr_field_access(var, name, line);
        if (!e) { expr_free(elem); return NULL; }
        e->field.elem = elem;
        if (!dot) return e;
        elem = e;
        path = dot + 1;
    }
}

/* target = value, target a field (taken) */
static stmt_t *field_assignment(expr_t *target, expr_t *value, int line) {
    stmt_t *s = target ? stmt_field_assign(target->field.var_name, target->field.field_name, value, line) : NULL;
    if (s) { s->field_assign.elem = target->field.elem; target->field.elem = NULL; }
    else expr_free(value);
    expr_free(target);
    return s;
}

static void parser_error_detail(parser_t *p, error_t err, const char *detail) {
    if (!lexer_error(p)) {
        p->error = err;
        p->error_line = lexer_peek(&p->lex)->line;
        strncpy(p->error_detail, detail, 127);
        p->error_detail[127] = '\0';
    }
}

static int expect(parser_t *p, token_type_t type) {
    if (lexer_check(&p->lex, type)) {
        lexer_skip(&p->lex);
        return 1;
    }
    const char *expected = token_type_name(type);
    const char *got = token_type_name(lexer_peek(&p->lex)->type);
    char detail[128];
    snprintf(detail, sizeof(detail), "Expected %s, got %s", expected, got);
    parser_error_detail(p, ERR_UNEXPECTED_TOKEN, detail);
    return 0;
}

static val_type_t var_type_from_name(const char *name) {
    int len = (int)strlen(name);
    if (len > 0) {
        char last = name[len - 1];
        if (last == '$') return VAL_STRING;
        if (last == '%') return VAL_INTEGER;
        if (last == '&') return VAL_LONG;
        if (last == '#') return VAL_DOUBLE;
    }
    return VAL_SINGLE;
}

/* --- Expression parsing (precedence climbing) --- */

/* a # before an argument: QBasic has one before INPUT$'s file alone */
static void file_hash(parser_t *p, const char *name, int second) {
    if (lexer_match(&p->lex, TOK_HASH) && !(second && strcmp(name, "INPUT$") == 0))
        lexer_note(&p->lex, "hash", "a # in %s's arguments", name);
}

static expr_t *parse_primary(parser_t *p) {
    token_t *tok = lexer_peek(&p->lex);

    if (tok->type == TOK_INTEGER_LIT) {
        /* an integer literal: INTEGER to 32767, LONG beyond (or with &);
         * a % that does not fit is an Overflow.  (Literals are read where
         * they lie, which is good until the next token is.) */
        lexer_skip(&p->lex);
        if ((tok->suffix == '%' && !INT16_OK(tok->ival)) || tok->bad) {
            parser_error(p, ERR_OVERFLOW);
            return NULL;
        }
        return expr_literal(tok->suffix == '&' ? val_long(tok->ival) : val_integer(tok->ival), tok->line);
    }
    if (tok->type == TOK_DOUBLE_LIT) {
        value_t lv = tok->suffix == '#' ? val_double(tok->dval) : val_single(single_round(tok->dval));
        lexer_skip(&p->lex);
        /* a literal out of its type's range: QBasic's Overflow on loading */
        if (val_check_range(&lv) != ERR_NONE || tok->bad) {
            parser_error(p, ERR_OVERFLOW);
            return NULL;
        }
        return expr_literal(lv, tok->line);
    }
    if (tok->type == TOK_STRING_LIT) {
        value_t v = val_string_cstr(tok->text);
        expr_t *e = expr_literal(v, tok->line);
        lexer_skip(&p->lex);
        val_clear(&v);
        return e;
    }
    if (tok->type == TOK_IDENT) {
        token_t t = lexer_next(&p->lex);
        {
            char rec[64], field[64];
            p->was_const = 0;
            if (!record_split(p, &t, rec, field)) canon_tok(p, &t);
        }
        if (lexer_check(&p->lex, TOK_LPAREN)) {
            lexer_skip(&p->lex);
            expr_t *call = expr_call(t.text, t.line);
            if (!lexer_check(&p->lex, TOK_RPAREN)) {
                file_hash(p, t.text, 0);
                p->array_word = strcmp(t.text, "LBOUND") == 0 || strcmp(t.text, "UBOUND") == 0 ||
                                strcmp(t.text, "JOIN$") == 0;
                expr_t *arg = parse_expr(p);
                if (!arg) { expr_free(call); return NULL; }
                expr_call_add_arg(call, arg);
                while (lexer_match(&p->lex, TOK_COMMA)) {
                    file_hash(p, t.text, 1);
                    arg = parse_expr(p);
                    if (!arg) { expr_free(call); return NULL; }
                    if (!room_for(p, call->call.nargs)) { expr_free(arg); expr_free(call); return NULL; }
                    expr_call_add_arg(call, arg);
                }
            }
            if (call->call.nargs > 8) p->wide_calls = 1;
            if (!expect(p, TOK_RPAREN)) { expr_free(call); return NULL; }
            if (strncmp(t.text, "FN", 2) == 0)      /* (a DEF FN's arguments go by value) */
                for (int i = 0; i < call->call.nargs; i++) call->call.args[i]->paren = 1;
            /* an array of records' element's field: ident(subscripts).field */
            if (lexer_check(&p->lex, TOK_DOT)) {
                lexer_skip(&p->lex);
                if (!lexer_check(&p->lex, TOK_IDENT)) {
                    expr_free(call); parser_error(p, ERR_SYNTAX); return NULL;
                }
                token_t field = field_token(p);
                expr_t *fe = field_path(t.text, call, field.text, t.line);
                if (!fe) parser_error(p, ERR_OUT_OF_MEMORY);
                return fe;
            }
            return call;
        }
        {                               /* rec.field, read as one name */
            char rec[64], field[64];
            if (record_split(p, &t, rec, field))
                return field_path(rec, NULL, field, t.line);
        }
        /* Check for field access: ident.field */
        if (lexer_check(&p->lex, TOK_DOT)) {
            lexer_skip(&p->lex); /* consume . */
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            token_t field = field_token(p);
            return field_path(t.text, NULL, field.text, t.line);
        }
        {
            expr_t *e = expr_variable(t.text, var_type_from_name(t.text), t.line);
            if (e && p->was_const) e->paren = 1;        /* (an argument by value) */
            return e;
        }
    }
    /* SCREEN(row, col[, attribute]): the text screen's character there */
    if (tok->type == TOK_SCREEN) {
        token_t t = lexer_next(&p->lex);
        if (!expect(p, TOK_LPAREN)) return NULL;
        expr_t *call = expr_call("SCREEN", t.line);
        if (!call) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
        do {
            expr_t *arg = parse_expr(p);
            if (!arg) { expr_free(call); return NULL; }
            expr_call_add_arg(call, arg);
        } while (lexer_match(&p->lex, TOK_COMMA));
        if (!expect(p, TOK_RPAREN)) { expr_free(call); return NULL; }
        return call;
    }
    /* PLAY(n): the notes left in the music queue */
    if (tok->type == TOK_PLAY) {
        token_t t = lexer_next(&p->lex);
        if (!expect(p, TOK_LPAREN)) return NULL;
        expr_t *call = expr_call("PLAY", t.line), *arg = parse_expr(p);
        if (!call || !arg) { expr_free(call); expr_free(arg); return NULL; }
        expr_call_add_arg(call, arg);
        if (!expect(p, TOK_RPAREN)) { expr_free(call); return NULL; }
        return call;
    }
    /* SEEK(#n) as function in expression context */
    if (tok->type == TOK_SEEK) {
        token_t t = lexer_next(&p->lex);
        if (lexer_match(&p->lex, TOK_LPAREN)) {
            expr_t *call = expr_call("SEEK", t.line);
            file_hash(p, "SEEK", 0);
            expr_t *arg = parse_expr(p);
            if (!arg) { expr_free(call); return NULL; }
            expr_call_add_arg(call, arg);
            if (!expect(p, TOK_RPAREN)) { expr_free(call); return NULL; }
            return call;
        }
        parser_error_detail(p, ERR_SYNTAX, "Expected ( after SEEK in expression");
        return NULL;
    }
    if (tok->type == TOK_LPAREN) {
        lexer_skip(&p->lex);
        expr_t *e = parse_expr(p);
        if (!e) return NULL;
        if (!expect(p, TOK_RPAREN)) { expr_free(e); return NULL; }
        e->paren = 1;
        return e;
    }

    {
        char detail[128];
        const char *got = token_type_name(lexer_peek(&p->lex)->type);
        snprintf(detail, sizeof(detail), "Expected expression, got %s", got);
        parser_error_detail(p, ERR_SYNTAX, detail);
    }
    return NULL;
}

/* The operators, tightest first, as QuickBASIC and GW-BASIC have them
 * (ECMA-55 agrees where it has them): ^ (left to right, so 2^3^2 is
 * 64); negation (-2^2 is -4, 2^-1 is .5); * and /; \; MOD; + and -;
 * the comparisons (left to right); NOT; AND; OR; XOR; EQV; IMP. */

static expr_t *parse_not(parser_t *p);
static expr_t *parse_unary(parser_t *p);

/* ^'s right operand: a primary, or a signed one.  A minus there negates
 * all the powers after it, as anywhere else: 2 ^ -2 ^ 3 is 2 ^ -(2 ^ 3)
 * (QBasic; a plus does not, and 2 ^ +2 ^ 3 is 64).  (A NOT may begin any
 * operator's: it takes all that binds tighter than itself, as always, so
 * 2 * NOT 3 + 1 is 2 * (NOT 4)) */
/* An expression: parentheses (or calls) in parentheses, and operators, no
 * more than reading and walking it has stack for */
#define EXPR_DEPTH 200
#define EXPR_LENGTH 1000

static int more_operators(parser_t *p) {
    if (++p->expr_length < EXPR_LENGTH) return 1;
    if (p->error == ERR_NONE) parser_error_detail(p, ERR_SYNTAX, "an expression too long");
    return 0;
}

static expr_t *binary(parser_t *p, binop_t op, expr_t *l, expr_t *r, int line) {
    more_operators(p);
    return expr_binary(op, l, r, line);
}

static expr_t *parse_pow_operand(parser_t *p) {
    if (lexer_check(&p->lex, TOK_NOT)) return parse_not(p);
    if (lexer_check(&p->lex, TOK_MINUS)) {
        token_t t = lexer_next(&p->lex);
        if (!more_operators(p)) return NULL;
        expr_t *operand = parse_unary(p);
        if (!operand) return NULL;
        return expr_unary(OP_NEG, operand, t.line);
    }
    if (lexer_match(&p->lex, TOK_PLUS))
        return parse_pow_operand(p);
    return parse_primary(p);
}

static expr_t *parse_power(parser_t *p) {
    expr_t *left = parse_primary(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_CARET)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_pow_operand(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_POW, left, right, line);
    }
    return left;
}

static expr_t *parse_unary(parser_t *p) {
    if (lexer_check(&p->lex, TOK_NOT)) return parse_not(p);
    if (lexer_check(&p->lex, TOK_MINUS)) {
        token_t t = lexer_next(&p->lex);
        if (!more_operators(p)) return NULL;
        expr_t *operand = parse_unary(p);
        if (!operand) return NULL;
        return expr_unary(OP_NEG, operand, t.line);
    }
    if (lexer_match(&p->lex, TOK_PLUS))
        return parse_unary(p);
    return parse_power(p);
}

static expr_t *parse_mul(parser_t *p) {
    expr_t *left = parse_unary(p);
    if (!left) return NULL;
    while (1) {
        binop_t op;
        if (lexer_check(&p->lex, TOK_STAR))           op = OP_MUL;
        else if (lexer_check(&p->lex, TOK_SLASH))     op = OP_DIV;
        else break;
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_unary(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, op, left, right, line);
    }
    return left;
}

static expr_t *parse_idiv(parser_t *p) {
    expr_t *left = parse_mul(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_BACKSLASH)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_mul(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_IDIV, left, right, line);
    }
    return left;
}

static expr_t *parse_mod(parser_t *p) {
    expr_t *left = parse_idiv(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_MOD)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_idiv(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_MOD, left, right, line);
    }
    return left;
}

static expr_t *parse_add(parser_t *p) {
    expr_t *left = parse_mod(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_PLUS) || lexer_check(&p->lex, TOK_MINUS) ||
           lexer_check(&p->lex, TOK_AMPERSAND)) {
        binop_t op;
        if (lexer_check(&p->lex, TOK_AMPERSAND)) op = OP_STRCAT;
        else if (lexer_check(&p->lex, TOK_PLUS)) op = OP_ADD;
        else op = OP_SUB;
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_mod(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, op, left, right, line);
    }
    return left;
}

/* a comparison's operator, if one is next: two characters in either
 * order, blanks between them or none (=< is <=, > < is <>) */
static int take_compare(parser_t *p, cmpop_t *op) {
    enum { LT = 1, EQ = 2, GT = 4 };
    static const cmpop_t ops[] = { CMP_EQ, CMP_LT, CMP_EQ, CMP_LE, CMP_GT, CMP_NE, CMP_GE };
    int is = 0;
    for (;;) {
        token_type_t t = lexer_peek(&p->lex)->type;
        int c = t == TOK_LT ? LT : t == TOK_EQ ? EQ : t == TOK_GT ? GT :
                t == TOK_LE ? LT | EQ : t == TOK_GE ? GT | EQ : t == TOK_NE ? LT | GT : 0;
        if (!c || (is & c) || (is | c) == (LT | EQ | GT)) break;
        is |= c;
        lexer_skip(&p->lex);
    }
    if (is) *op = ops[is];
    return is;
}

static expr_t *parse_comparison(parser_t *p) {
    expr_t *left = parse_add(p);
    cmpop_t op;
    if (!left) return NULL;
    while (1) {
        int line = lexer_peek(&p->lex)->line;
        if (!take_compare(p, &op)) break;
        expr_t *right = parse_add(p);
        if (!right) { expr_free(left); return NULL; }
        left = expr_compare(op, left, right, line);
    }
    return left;
}

static expr_t *parse_not(parser_t *p) {
    if (lexer_check(&p->lex, TOK_NOT)) {
        token_t t = lexer_next(&p->lex);
        if (!more_operators(p)) return NULL;
        expr_t *operand = parse_not(p);
        if (!operand) return NULL;
        return expr_unary(OP_NOT, operand, t.line);
    }
    return parse_comparison(p);
}

static expr_t *parse_and(parser_t *p) {
    expr_t *left = parse_not(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_AND)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_not(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_AND, left, right, line);
    }
    return left;
}

static expr_t *parse_or(parser_t *p) {
    expr_t *left = parse_and(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_OR)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_and(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_OR, left, right, line);
    }
    return left;
}

static expr_t *parse_xor(parser_t *p) {
    expr_t *left = parse_or(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_XOR)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_or(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_XOR, left, right, line);
    }
    return left;
}

static expr_t *parse_eqv(parser_t *p) {
    expr_t *left = parse_xor(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_EQV)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_xor(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_EQV, left, right, line);
    }
    return left;
}

static expr_t *parse_imp(parser_t *p) {
    expr_t *left = parse_eqv(p);
    if (!left) return NULL;
    while (lexer_check(&p->lex, TOK_IMP)) {
        int line = lexer_peek(&p->lex)->line;
        lexer_skip(&p->lex);
        expr_t *right = parse_eqv(p);
        if (!right) { expr_free(left); return NULL; }
        left = binary(p, OP_IMP, left, right, line);
    }
    return left;
}

static expr_t *parse_expr(parser_t *p) {
    expr_t *e = NULL;
    if (p->expr_depth == 0) p->expr_length = 0;
    if (p->expr_depth >= EXPR_DEPTH) {
        parser_error_detail(p, ERR_SYNTAX, "an expression nested too deep");
        return NULL;
    }
    p->expr_depth++;
    e = parse_imp(p);
    p->expr_depth--;
    return e;
}

/* --- Helpers --- */

static void skip_eol(parser_t *p) {
    while (lexer_check(&p->lex, TOK_EOL))
        lexer_skip(&p->lex);
}

static int at_stmt_end(parser_t *p) {
    token_type_t t = lexer_peek(&p->lex)->type;
    return t == TOK_EOL || t == TOK_EOF || t == TOK_COLON ||
           t == TOK_ELSE;
}

/* the word the parser is at, len characters, has only labels and colons
 * before it on its line (a block IF's lines must, in QuickBASIC) */
static int leads_line(parser_t *p, int len) {
    const char *src = p->lex.src;
    int q = lexer_peek(&p->lex)->type == TOK_EOF ? 0 : p->lex.pos - len, i = q;
    while (i > 0 && src[i - 1] != '\n') i--;
    for (;;) {
        int w;
        while (i < q && (src[i] == ' ' || src[i] == '\t' || src[i] == ':')) i++;
        if (i >= q) return 1;
        for (w = i; w < q && (isalnum((unsigned char)src[w]) || src[w] == '.' || src[w] == '_'); w++) ;
        if (w == i) return 0;
        if (!isdigit((unsigned char)src[i])) {
            while (w < q && src[w] == ' ') w++;
            if (w >= q || src[w] != ':' || strncasecmp(src + i, "ELSE:", 5) == 0 || strncasecmp(src + i, "ELSE ", 5) == 0)
                return 0;
        }
        i = w;
    }
}

static void must_lead(parser_t *p, int leads, int line, const char *what) {
    int at = p->lex.line;
    if (leads) return;
    p->lex.line = line;
    lexer_note(&p->lex, "not-first", "%s must begin its line", what);
    p->lex.line = at;
}

/* at ENDIF, which QuickBASIC reads as END IF where a block IF is open */
static int at_endif(parser_t *p) {
    token_t *t = lexer_peek(&p->lex);
    return t->type == TOK_IDENT && !t->suffix && strcmp(t->text, "ENDIF") == 0;
}

/* Check if current token is END followed by a specific keyword */
static int check_end_keyword(parser_t *p, token_type_t kw) {
    if (kw == TOK_IF && at_endif(p)) return 1;
    if (!lexer_check(&p->lex, TOK_END)) return 0;
    int save_pos = p->lex.pos;
    int save_line = p->lex.line;
    int save_has = p->lex.has_cur;
    token_t save_cur = p->lex.cur;
    token_type_t save_prev = p->lex.prev;
    int save_prev_first = p->lex.prev_first;

    lexer_skip(&p->lex);
    int result = lexer_check(&p->lex, kw);

    /* Restore */
    p->lex.pos = save_pos;
    p->lex.line = save_line;
    p->lex.has_cur = save_has;
    p->lex.cur = save_cur;
    p->lex.prev = save_prev;
    p->lex.prev_first = save_prev_first;
    return result;
}

/* Consume END <keyword> */
static void consume_end_keyword(parser_t *p, token_type_t kw) {
    if (kw == TOK_IF) {
        int one = at_endif(p);
        must_lead(p, leads_line(p, one ? 5 : 3), p->lex.line, "END IF");
        if (one) { lexer_skip(&p->lex); return; }
    }
    lexer_skip(&p->lex); /* END */
    lexer_skip(&p->lex); /* keyword */
}

/* --- Block parsing --- */

/* Parse block of statements until a terminator is found.
   Terminators are checked by the caller; this function stops when:
   - EOF
   - END IF (if until_end_if)
   - ELSE (if until_else)
   - WEND (if until_wend)
   - NEXT (if until_next)
   - LOOP (if until_loop)
   - CASE / CASE ELSE / END SELECT (if until_case)
   - END SUB (if until_end_sub)
   - END FUNCTION (if until_end_func)
*/
#define BLK_END_IF   0x01
#define BLK_ELSE     0x02
#define BLK_WEND     0x04
#define BLK_LOOP     0x10
#define BLK_CASE     0x20
#define BLK_END_SUB  0x40
#define BLK_END_FUNC 0x80
#define BLK_END_TYPE 0x100
#define BLK_END_DEF  0x200

#define BLOCK_DEPTH 1000        /* (a block in a block: no deeper than the stack holds) */

static stmt_t *parse_block(parser_t *p, int flags) {
    stmt_t *head = NULL;
    stmt_t *tail = NULL;

    if (p->blocks >= BLOCK_DEPTH) {
        parser_error_detail(p, ERR_SYNTAX, "blocks nested too deep");
        return NULL;
    }
    p->blocks++;
    p->unended = 0;
    while (1) {
        skip_eol(p);
        token_type_t tt = lexer_peek(&p->lex)->type;
        if (tt == TOK_EOF) { p->unended = 1; break; }

        /* Check terminators */
        if ((flags & BLK_END_IF) && check_end_keyword(p, TOK_IF)) {
            consume_end_keyword(p, TOK_IF);
            break;
        }
        /* (either ends either, as in QuickBASIC) */
        if ((flags & (BLK_END_SUB | BLK_END_FUNC)) &&
            (check_end_keyword(p, TOK_SUB) || check_end_keyword(p, TOK_FUNCTION))) {
            consume_end_keyword(p, TOK_SUB);
            break;
        }
        if ((flags & BLK_END_DEF) && check_end_keyword(p, TOK_DEF)) {
            consume_end_keyword(p, TOK_DEF);
            break;
        }
        if ((flags & BLK_END_IF) && check_end_keyword(p, TOK_SELECT)) {
            p->unended = 1;             /* (a SELECT's end, its CASE's IF still open) */
            break;
        }
        if ((flags & BLK_ELSE) && (tt == TOK_ELSE || tt == TOK_ELSEIF)) break;
        if ((flags & BLK_WEND) && tt == TOK_WEND) break;
        if ((flags & BLK_LOOP) && tt == TOK_LOOP) break;
        if ((flags & BLK_CASE) && (tt == TOK_CASE || check_end_keyword(p, TOK_SELECT)))
            break;

        if (lexer_check(&p->lex, TOK_COLON)) {
            lexer_skip(&p->lex);
            continue;
        }

        stmt_t *s = parse_stmt(p);
        if (!s) {
            if (p->error != ERR_NONE) { stmt_free(head); p->blocks--; return NULL; }
            break;
        }
        stmt_append(&head, &tail, s);
    }
    p->blocks--;
    return head;
}

/* the block just parsed came to the end of the program instead of to its
 * own: what is wrong, at the line it starts on.  1 when there is an error */
static int block_unended(parser_t *p, int line, const char *what) {
    if (p->error == ERR_NONE && p->unended) {
        parser_error_detail(p, ERR_SYNTAX, what);
        p->error_line = line;
    }
    return p->error != ERR_NONE;
}

/* --- Statement parsing --- */

/* PRINT's items: expressions, each followed by ; or , or nothing.  An
 * item may be empty (PRINT ,"A" and PRINT "A",,B), and two side by side
 * have a ; between them (PRINT "A" B), as in GW-BASIC and QuickBASIC.
 * USING and its format may come once, before any of them: *using_expr and
 * *using_at, the items before it.  After it each item has an expression:
 * QBasic refuses PRINT USING f$; 1;;2. */
static int parse_print_items(parser_t *p, stmt_t *s, expr_t **using_expr, int *using_at,
                             int (*add)(stmt_t *, expr_t *, char)) {
    int n = 0;
    for (;;) {
        expr_t *e = NULL;
        char sep;
        if (!*using_expr && lexer_match(&p->lex, TOK_USING)) {
            *using_at = n;
            *using_expr = parse_expr(p);
            if (!*using_expr || p->error != ERR_NONE) return 0;
            if (!lexer_match(&p->lex, TOK_SEMICOLON)) { parser_error(p, ERR_SYNTAX); return 0; }
        }
        if (at_stmt_end(p)) return 1;
        if (*using_expr || (!lexer_check(&p->lex, TOK_SEMICOLON) && !lexer_check(&p->lex, TOK_COMMA))) {
            e = parse_expr(p);
            if (!e || p->error != ERR_NONE) {
                expr_free(e);
                return 0;
            }
        }
        if (lexer_match(&p->lex, TOK_SEMICOLON)) sep = ';';
        else if (lexer_match(&p->lex, TOK_COMMA)) sep = ',';
        else if (at_stmt_end(p)) {
            /* a PRINT that ends with TAB() or SPC() ends no line */
            sep = (e && e->type == EXPR_CALL && (strcmp(e->call.name, "TAB") == 0 ||
                                                 strcmp(e->call.name, "SPC") == 0)) ? ';' : '\0';
        }
        else sep = ';';
        if (add(s, e, sep) < 0) {
            expr_free(e);
            parser_error(p, ERR_OUT_OF_MEMORY);
            return 0;
        }
        n++;
        if (sep == '\0') return 1;
    }
}

static stmt_t *parse_print(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    /* PRINT #n, ... → file output */
    if (lexer_check(&p->lex, TOK_HASH))
        return parse_print_file(p);
    stmt_t *s = stmt_print(line);
    if (!parse_print_items(p, s, &s->print.using_expr, &s->print.using_at, stmt_print_add)) {
        stmt_free(s);
        return NULL;
    }
    return s;
}

/* A READ or INPUT target: a variable, an array element, or a field */
static int parse_target(parser_t *p, stmt_t *s, int (*add)(stmt_t *, expr_t *)) {
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error_detail(p, ERR_SYNTAX, "Expected variable");
        return 0;
    }
    expr_t *e = parse_primary(p);
    if (!e) return 0;
    if (e->type != EXPR_VARIABLE && e->type != EXPR_CALL && e->type != EXPR_FIELD_ACCESS) {
        expr_free(e);
        parser_error_detail(p, ERR_SYNTAX, "Expected variable");
        return 0;
    }
    if (add(s, e) < 0) {
        expr_free(e);
        parser_error(p, ERR_OUT_OF_MEMORY);
        return 0;
    }
    return 1;
}

static stmt_t *parse_input(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    /* INPUT #n, var → file input */
    if (lexer_check(&p->lex, TOK_HASH))
        return parse_input_file(p);
    char *prompt = NULL;
    int no_question = 0, same_line = lexer_match(&p->lex, TOK_SEMICOLON);
    if (lexer_check(&p->lex, TOK_STRING_LIT)) {
        token_t t = lexer_next(&p->lex);
        prompt = strdup(t.text);
        if (!prompt) {
            parser_error(p, ERR_OUT_OF_MEMORY); return NULL;
        }
        if (!lexer_match(&p->lex, TOK_SEMICOLON)) {
            if (!expect(p, TOK_COMMA)) { free(prompt); return NULL; }
            no_question = 1;
        }
    }
    stmt_t *s = stmt_input(prompt, line);
    free(prompt);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->input.no_question = no_question;
    s->input.same_line = same_line;
    do {
        if (!parse_target(p, s, stmt_input_add_target)) { stmt_free(s); return NULL; }
    } while (lexer_match(&p->lex, TOK_COMMA));
    return s;
}

static stmt_t *parse_cls(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume CLS */
    expr_t *mode = NULL;
    if (!at_stmt_end(p) && !(mode = parse_expr(p))) return NULL;
    stmt_t *s = stmt_cls(line);
    if (s) s->cls_stmt.mode = mode;
    else expr_free(mode);
    return s;
}

static stmt_t *parse_setting(parser_t *p, const char *what, int line);
static stmt_t *setting_of(parser_t *p, const char *what, expr_t **e, int n, int line);
static int expr_is_text(const expr_t *e);
static int parse_optional(parser_t *p, expr_t **e, int max);

/* LOCATE [row] [, [col] [, cursor [, start [, stop]]]]: a row or a
 * column left out keeps the cursor's (QuickBASIC); the cursor's shape
 * evaluated, no more */
static stmt_t *parse_locate(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, n;
    expr_t *e[5];
    stmt_t *s;
    lexer_skip(&p->lex); /* consume LOCATE */
    if ((n = parse_optional(p, e, 5)) < 0) return NULL;
    if (n > 2) return setting_of(p, "LOCATE CURSOR", e, 5, line);   /* (the cursor's look) */
    if (!(s = stmt_locate(e[0], e[1], line))) { expr_free(e[0]); expr_free(e[1]); }
    return s;
}

static stmt_t *parse_color(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, n;
    expr_t *e[3];
    stmt_t *s;
    lexer_skip(&p->lex); /* consume COLOR */
    if ((n = parse_optional(p, e, 3)) < 0) return NULL;
    if (n == 0 || n > 2) return setting_of(p, "COLOR BORDER", e, 3, line);  /* (COLOR alone: an error, run) */
    if (!(s = stmt_color(e[0], e[1], e[0] != NULL, e[1] != NULL, line))) { expr_free(e[0]); expr_free(e[1]); }
    return s;
}

/* --- Graphics statements (tube fb) --- */

/* [STEP] ( x , y ) */
static int parse_gfx_coord(parser_t *p, expr_t **x, expr_t **y, int *step) {
    *step = lexer_match(&p->lex, TOK_STEP) ? 1 : 0;
    if (!expect(p, TOK_LPAREN)) return 0;
    *x = parse_expr(p);
    if (!*x) return 0;
    if (!expect(p, TOK_COMMA)) return 0;
    *y = parse_expr(p);
    if (!*y) return 0;
    if (!expect(p, TOK_RPAREN)) return 0;
    return 1;
}

/* VIEW [[SCREEN] (x1, y1)-(x2, y2)[, [color][, border]]] and WINDOW
 * [[SCREEN] (x1, y1)-(x2, y2)] (the keyword consumed) */
static stmt_t *parse_view_window(parser_t *p, stmt_type_t type, int line) {
    stmt_t *s = stmt_alloc(type, line);
    int step;
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (at_stmt_end(p)) return s;               /* (alone: the whole screen again) */
    s->gfx.box = lexer_match(&p->lex, TOK_SCREEN);
    s->gfx.has_from = 1;
    if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &step) || step || !expect(p, TOK_MINUS) ||
        !parse_gfx_coord(p, &s->gfx.x2, &s->gfx.y2, &step) || step) {
        if (step) parser_error(p, ERR_SYNTAX);
        stmt_free(s);
        return NULL;
    }
    if (type == STMT_VIEW && lexer_match(&p->lex, TOK_COMMA)) {
        if (!lexer_check(&p->lex, TOK_COMMA) && !(s->gfx.color = parse_expr(p))) {
            stmt_free(s); return NULL;
        }
        if (lexer_match(&p->lex, TOK_COMMA) && !(s->gfx.aux = parse_expr(p))) {
            stmt_free(s); return NULL;
        }
    }
    return s;
}

/* PSET/PRESET [STEP](x, y)[, color] */
static stmt_t *parse_pset(parser_t *p, int preset) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    stmt_t *s = stmt_alloc(STMT_PSET, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->gfx.preset = preset;
    if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &s->gfx.step1)) {
        stmt_free(s); return NULL;
    }
    if (lexer_match(&p->lex, TOK_COMMA)) {
        s->gfx.color = parse_expr(p);
        if (!s->gfx.color) { stmt_free(s); return NULL; }
    }
    return s;
}

/* LINE [[STEP](x1, y1)]-[STEP](x2, y2)[, [color][, [B|BF][, style]]]
 * (LINE itself is already consumed; style is parsed and ignored) */
static stmt_t *parse_line_graphics(parser_t *p, int line) {
    stmt_t *s = stmt_alloc(STMT_LINE_G, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (!lexer_check(&p->lex, TOK_MINUS)) {
        s->gfx.has_from = 1;
        if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &s->gfx.step1)) {
            stmt_free(s); return NULL;
        }
    }
    if (!expect(p, TOK_MINUS)) { stmt_free(s); return NULL; }
    if (!parse_gfx_coord(p, &s->gfx.x2, &s->gfx.y2, &s->gfx.step2)) {
        stmt_free(s); return NULL;
    }
    if (lexer_match(&p->lex, TOK_COMMA)) {
        if (!lexer_check(&p->lex, TOK_COMMA) && !at_stmt_end(p)) {
            s->gfx.color = parse_expr(p);
            if (!s->gfx.color) { stmt_free(s); return NULL; }
        }
        if (lexer_match(&p->lex, TOK_COMMA)) {
            if (lexer_check(&p->lex, TOK_IDENT)) {
                token_t bt = lexer_next(&p->lex);
                if (strcmp(bt.text, "B") == 0 || strcmp(bt.text, "b") == 0) {
                    s->gfx.box = 1;
                } else if (strcmp(bt.text, "BF") == 0 || strcmp(bt.text, "bf") == 0 ||
                           strcmp(bt.text, "Bf") == 0 || strcmp(bt.text, "bF") == 0) {
                    s->gfx.box = 2;
                } else {
                    parser_error_detail(p, ERR_SYNTAX, "Expected B or BF");
                    stmt_free(s); return NULL;
                }
            }
            if (lexer_match(&p->lex, TOK_COMMA)) {
                s->gfx.start = parse_expr(p);    /* its style, a mask of 16 pixels */
                if (!s->gfx.start) { stmt_free(s); return NULL; }
            }
        }
    }
    return s;
}

/* CIRCLE [STEP](x, y), r[, [color][, [start][, [end][, aspect]]]] */
static stmt_t *parse_circle(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    stmt_t *s = stmt_alloc(STMT_CIRCLE, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &s->gfx.step1)) {
        stmt_free(s); return NULL;
    }
    if (!expect(p, TOK_COMMA)) { stmt_free(s); return NULL; }
    s->gfx.x2 = parse_expr(p);   /* radius */
    if (!s->gfx.x2) { stmt_free(s); return NULL; }
    /* [, [color][, [start][, [end][, aspect]]]]: each may be left out */
    expr_t **opt[4] = { &s->gfx.color, &s->gfx.start, &s->gfx.end, &s->gfx.aspect };
    for (int i = 0; i < 4 && lexer_match(&p->lex, TOK_COMMA); i++) {
        if (lexer_check(&p->lex, TOK_COMMA) || (i < 3 && at_stmt_end(p))) continue;
        if (!(*opt[i] = parse_expr(p))) { stmt_free(s); return NULL; }
    }
    return s;
}

/* PAINT [STEP](x, y)[, paint[, border]] */
static stmt_t *parse_paint(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    stmt_t *s = stmt_alloc(STMT_PAINT, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &s->gfx.step1)) {
        stmt_free(s); return NULL;
    }
    if (lexer_match(&p->lex, TOK_COMMA)) {
        if (!lexer_check(&p->lex, TOK_COMMA)) {         /* (PAINT (x, y), , border: the color in force) */
            s->gfx.color = parse_expr(p);
            if (!s->gfx.color) { stmt_free(s); return NULL; }
        }
        if (lexer_match(&p->lex, TOK_COMMA)) {
            if (!lexer_check(&p->lex, TOK_COMMA)) {     /* (PAINT (x, y), a$, , bg$) */
                s->gfx.aux = parse_expr(p);
                if (!s->gfx.aux) { stmt_free(s); return NULL; }
            }
            if (lexer_match(&p->lex, TOK_COMMA)) {      /* the background, for a tile */
                s->gfx.start = parse_expr(p);
                if (!s->gfx.start) { stmt_free(s); return NULL; }
            }
        }
    }
    return s;
}

static stmt_t *parse_assign(parser_t *p, const char *name) {
    int line = lexer_peek(&p->lex)->line;
    val_type_t vt = var_type_from_name(name);
    if (!expect(p, TOK_EQ)) return NULL;
    expr_t *val = parse_expr(p);
    if (!val) return NULL;
    return stmt_assign(name, vt, val, line);
}

/* A single-line IF's THEN or ELSE: the statements to the end of the
 * line (or to the ELSE), separated by colons.  A line number there is a
 * GOTO, not a label as it is at the start of a line. */
static int at_line_end(parser_t *p) {
    return lexer_check(&p->lex, TOK_EOL) || lexer_check(&p->lex, TOK_EOF);
}

static stmt_t *parse_if_branch(parser_t *p) {
    stmt_t *head = NULL, *tail = NULL;
    while (1) {
        token_t *tok;
        stmt_t *s;
        while (lexer_match(&p->lex, TOK_COLON)) {}      /* (empty statements: IF c THEN : : ...) */
        if (at_line_end(p) || lexer_check(&p->lex, TOK_ELSE)) break;    /* (THEN ELSE ...: none) */
        tok = lexer_peek(&p->lex);
        if (tok->type == TOK_INTEGER_LIT) {
            char target[64];
            int line = tok->line;
            int_label(target, tok->ival);
            lexer_skip(&p->lex);
            s = stmt_goto(target, line);
        } else {
            s = parse_stmt(p);
        }
        if (!s) {
            if (p->error != ERR_NONE) { stmt_free(head); return NULL; }
        } else {
            stmt_append(&head, &tail, s);
        }
        if (!lexer_check(&p->lex, TOK_COLON)) break;
    }
    return head;
}

static stmt_t *parse_block_else(parser_t *p, int line);
static stmt_t *parse_elseif(parser_t *p);

static stmt_t *parse_if(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, leads = leads_line(p, 2);
    lexer_skip(&p->lex);
    expr_t *cond = parse_expr(p);
    if (!cond) return NULL;
    /* IF c THEN ..., or IF c GOTO n (GW-BASIC, QuickBASIC) */
    int then_line = lexer_check(&p->lex, TOK_GOTO);
    if (!lexer_check(&p->lex, TOK_GOTO) && !expect(p, TOK_THEN)) {
        expr_free(cond); return NULL;
    }

    /* Single-line form: not followed by EOL */
    if ((!lexer_check(&p->lex, TOK_EOL) || lexer_peek(&p->lex)->suffix == 'R') &&
        !lexer_check(&p->lex, TOK_EOF)) {
        if (lexer_check(&p->lex, TOK_INTEGER_LIT)) then_line = 1;
        stmt_t *then_body = parse_if_branch(p);
        stmt_t *else_body = NULL;
        if (lexer_check(&p->lex, TOK_ELSE)) {
            lexer_skip(&p->lex);
            else_body = parse_if_branch(p);
        }
        stmt_t *s = stmt_if(cond, then_body, else_body, line);
        if (s) s->if_stmt.then_line = then_line && then_body;
        return s;
    }

    /* Block form */
    must_lead(p, leads, line, "a block IF");
    stmt_t *then_body = parse_block(p, BLK_END_IF | BLK_ELSE);
    stmt_t *else_body = block_unended(p, line, "IF without END IF") ? NULL : parse_block_else(p, line);
    if (p->error != ERR_NONE) {
        expr_free(cond); stmt_free(then_body); stmt_free(else_body); return NULL;
    }
    return stmt_if(cond, then_body, else_body, line);
}

/* a block IF's ELSEIF ... or ELSE ...: its else branch (NULL at END IF) */
static stmt_t *parse_block_else(parser_t *p, int line) {
    if (lexer_check(&p->lex, TOK_ELSEIF)) must_lead(p, leads_line(p, 6), p->lex.line, "ELSEIF");
    else if (lexer_check(&p->lex, TOK_ELSE)) must_lead(p, leads_line(p, 4), p->lex.line, "a block IF's ELSE");
    if (lexer_check(&p->lex, TOK_ELSEIF))
        return parse_elseif(p);         /* a nested IF in the else branch */
    if (lexer_match(&p->lex, TOK_ELSE)) {
        stmt_t *body = parse_block(p, BLK_END_IF);
        block_unended(p, line, "IF without END IF");
        return body;
    }
    return NULL;
}

/* ELSEIF c THEN [statements on its line] then the block's lines (the
 * statements after THEN its first, QuickBASIC lets them be there) */
static stmt_t *parse_elseif(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    expr_t *cond = parse_expr(p);
    if (!cond) return NULL;
    if (!expect(p, TOK_THEN)) { expr_free(cond); return NULL; }
    stmt_t *head = NULL, *tail = NULL;
    if (!lexer_check(&p->lex, TOK_EOL) && !lexer_check(&p->lex, TOK_EOF)) {
        head = parse_if_branch(p);
        if (p->error != ERR_NONE) { expr_free(cond); stmt_free(head); return NULL; }
        for (tail = head; tail && tail->next; tail = tail->next) ;
    }
    stmt_t *rest = parse_block(p, BLK_END_IF | BLK_ELSE);
    if (tail) tail->next = rest; else head = rest;
    if (block_unended(p, line, "IF without END IF")) { expr_free(cond); stmt_free(head); return NULL; }
    return stmt_if(cond, head, parse_block_else(p, line), line);
}

static stmt_t *parse_for(parser_t *p) {
    char rec[64], field[64];
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error_detail(p, ERR_SYNTAX, "Expected variable after FOR"); return NULL;
    }
    token_t var = lexer_next(&p->lex);
    canon_tok(p, &var);
    val_type_t vt = var_type_from_name(var.text);
    if (record_split(p, &var, rec, field))
        lexer_note(&p->lex, "expected-equals", "FOR %s: a record's field is no loop's variable", var.text);
    if (!expect(p, TOK_EQ)) return NULL;
    expr_t *start = parse_expr(p);
    if (!start) return NULL;
    if (!expect(p, TOK_TO)) { expr_free(start); return NULL; }
    expr_t *end = parse_expr(p);
    if (!end) { expr_free(start); return NULL; }
    expr_t *step = NULL;
    if (lexer_match(&p->lex, TOK_STEP)) {
        step = parse_expr(p);
        if (!step) { expr_free(start); expr_free(end); return NULL; }
    }
    /* the loop's body is what runs until its NEXT does: FOR and NEXT
     * are statements, matched when they run (see lower.c) */
    return stmt_for(var.text, vt, start, end, step, NULL, line);
}

/* NEXT [v [, v ...]] */
static stmt_t *parse_next(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    stmt_t *s = stmt_next(line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (lexer_check(&p->lex, TOK_IDENT)) {
        do {
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
            }
            token_t v = lexer_next(&p->lex);
            canon_tok(p, &v);
            stmt_next_add_var(s, v.text);
        } while (lexer_match(&p->lex, TOK_COMMA));
    }
    return s;
}

static stmt_t *parse_while(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex);
    expr_t *cond = parse_expr(p);
    if (!cond) return NULL;
    p->in_while++;
    stmt_t *body = parse_block(p, BLK_WEND);
    p->in_while--;
    if (!lexer_check(&p->lex, TOK_WEND)) {
        if (p->error == ERR_NONE) { parser_error(p, ERR_WHILE_WITHOUT_WEND); p->error_line = line; }
        expr_free(cond); stmt_free(body); return NULL;
    }
    lexer_skip(&p->lex);
    return stmt_while(cond, body, line);
}

static stmt_t *parse_do(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume DO */

    expr_t *pre_cond = NULL;
    int pre_until = 0;

    /* Check for DO WHILE/UNTIL expr */
    if (lexer_check(&p->lex, TOK_WHILE)) {
        lexer_skip(&p->lex);
        pre_cond = parse_expr(p);
        if (!pre_cond) return NULL;
    } else if (lexer_check(&p->lex, TOK_UNTIL)) {
        lexer_skip(&p->lex);
        pre_until = 1;
        pre_cond = parse_expr(p);
        if (!pre_cond) return NULL;
    }

    p->in_do++;
    stmt_t *body = parse_block(p, BLK_LOOP);
    p->in_do--;

    if (!lexer_check(&p->lex, TOK_LOOP)) {
        if (p->error == ERR_NONE) { parser_error(p, ERR_DO_WITHOUT_LOOP); p->error_line = line; }
        expr_free(pre_cond); stmt_free(body); return NULL;
    }
    int loop_line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume LOOP */

    expr_t *post_cond = NULL;
    int post_until = 0;

    /* Check for LOOP WHILE/UNTIL expr */
    if (lexer_check(&p->lex, TOK_WHILE)) {
        lexer_skip(&p->lex);
        post_cond = parse_expr(p);
        if (!post_cond) {
            expr_free(pre_cond); stmt_free(body); return NULL;
        }
    } else if (lexer_check(&p->lex, TOK_UNTIL)) {
        lexer_skip(&p->lex);
        post_until = 1;
        post_cond = parse_expr(p);
        if (!post_cond) {
            expr_free(pre_cond); stmt_free(body); return NULL;
        }
    }

    if (pre_cond && post_cond)
        lexer_note(&p->lex, "not-qb", "%s a condition at both ends", "DO ... LOOP with");
    stmt_t *s = stmt_do_loop(pre_cond, pre_until, post_cond, post_until, body, line);
    if (s) s->do_loop.loop_line = loop_line;
    return s;
}

static stmt_t *parse_select(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume SELECT */
    if (!expect(p, TOK_CASE)) return NULL;

    expr_t *test = parse_expr(p);
    if (!test) return NULL;

    case_clause_t *clauses = NULL;
    case_clause_t **tail = &clauses;

    while (1) {
        do skip_eol(p); while (lexer_match(&p->lex, TOK_COLON));
        if (lexer_check(&p->lex, TOK_EOF)) {
            p->unended = 1;
            block_unended(p, line, "SELECT without END SELECT");
            expr_free(test); case_clause_free(clauses); return NULL;
        }
        if (check_end_keyword(p, TOK_SELECT)) {
            consume_end_keyword(p, TOK_SELECT);
            break;
        }
        if (!lexer_check(&p->lex, TOK_CASE)) {
            parser_error(p, ERR_END_SELECT_EXPECTED);
            expr_free(test); case_clause_free(clauses); return NULL;
        }
        lexer_skip(&p->lex); /* consume CASE */

        case_clause_t *cc = case_clause_alloc();

        /* CASE ELSE */
        if (lexer_check(&p->lex, TOK_ELSE)) {
            lexer_skip(&p->lex);
            cc->is_else = 1;
            cc->body = parse_block(p, BLK_CASE);
            *tail = cc;
            tail = &cc->next;
            continue;
        }

        /* Parse match conditions (comma-separated) */
        while (1) {
            cmpop_t op;
            int is = lexer_match(&p->lex, TOK_IS), compares = take_compare(p, &op);
            if (is || compares) {
                /* CASE IS <op> expr; QBasic puts in an IS left out */
                if (!compares) {
                    parser_error(p, ERR_SYNTAX);
                    case_clause_free(cc); expr_free(test);
                    case_clause_free(clauses); return NULL;
                }
                expr_t *val = parse_expr(p);
                if (!val) {
                    case_clause_free(cc); expr_free(test);
                    case_clause_free(clauses); return NULL;
                }
                if (case_clause_add_is(cc, op, val) < 0) {
                    parser_error(p, ERR_OUT_OF_MEMORY);
                    case_clause_free(cc); expr_free(test);
                    case_clause_free(clauses); return NULL;
                }
            } else {
                /* CASE expr [TO expr] */
                expr_t *val = parse_expr(p);
                if (!val) {
                    case_clause_free(cc); expr_free(test);
                    case_clause_free(clauses); return NULL;
                }
                if (lexer_match(&p->lex, TOK_TO)) {
                    expr_t *hi = parse_expr(p);
                    if (!hi) {
                        expr_free(val); case_clause_free(cc);
                        expr_free(test); case_clause_free(clauses);
                        return NULL;
                    }
                    if (case_clause_add_range(cc, val, hi) < 0) {
                        parser_error(p, ERR_OUT_OF_MEMORY);
                        case_clause_free(cc); expr_free(test);
                        case_clause_free(clauses); return NULL;
                    }
                } else {
                    if (case_clause_add_value(cc, val) < 0) {
                        parser_error(p, ERR_OUT_OF_MEMORY);
                        case_clause_free(cc); expr_free(test);
                        case_clause_free(clauses); return NULL;
                    }
                }
            }
            if (!lexer_match(&p->lex, TOK_COMMA)) break;
        }

        cc->body = parse_block(p, BLK_CASE);
        *tail = cc;
        tail = &cc->next;
    }

    return stmt_select(test, clauses, line);
}

static stmt_t *parse_exit(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume EXIT */

    exit_type_t what;
    const char *outside = NULL;
    if (lexer_check(&p->lex, TOK_FOR))           { what = EXIT_FOR; lexer_skip(&p->lex); }
    else if (lexer_check(&p->lex, TOK_WHILE))    {
        what = EXIT_WHILE;
        lexer_skip(&p->lex);
        lexer_note(&p->lex, "not-qb", "%s is no QuickBASIC statement", "EXIT WHILE");
    }
    else if (lexer_check(&p->lex, TOK_DO))       { what = EXIT_DO; lexer_skip(&p->lex); }
    else if (lexer_check(&p->lex, TOK_SUB))      { what = EXIT_SUB; lexer_skip(&p->lex); }
    else if (lexer_check(&p->lex, TOK_FUNCTION)) { what = EXIT_FUNCTION; lexer_skip(&p->lex); }
    else if (lexer_check(&p->lex, TOK_DEF)) {
        if (!p->in_def_fn && !p->in_proc) { parser_error_detail(p, ERR_SYNTAX, "EXIT DEF outside a DEF FN"); return NULL; }
        what = EXIT_FUNCTION;
        lexer_skip(&p->lex);
    }
    else {
        parser_error(p, ERR_SYNTAX);
        return NULL;
    }
    if (what == EXIT_SUB || what == EXIT_FUNCTION) {    /* (QBasic: any of the three leaves what it is in) */
        if (p->in_def_fn || p->in_proc == 2) what = EXIT_FUNCTION;
        else if (p->in_proc == 1) what = EXIT_SUB;
        else outside = "EXIT SUB outside a SUB or FUNCTION";
    } else if (what == EXIT_DO && !p->in_do) outside = "EXIT DO outside a DO";
    else if (what == EXIT_WHILE && !p->in_while) outside = "EXIT WHILE outside a WHILE";
    if (outside) { parser_error_detail(p, ERR_SYNTAX, outside); p->error_line = line; return NULL; }
    return stmt_exit(what, line);
}

static const const_t *const_find(const parser_t *p, const char *name) {
    for (int i = p->nconsts - 1; i >= 0; i--)
        if (strcmp(p->consts[i].name, name) == 0) return &p->consts[i];
    return NULL;
}

/* e's value, as the program is read: literals and CONSTs, joined by what
 * QBasic lets a CONST's be.  1 with *v set (the caller's), 0 when e is
 * something else, -1 (an error set) when the value is none: 1 / 0 */
static int const_fold(parser_t *p, const expr_t *e, value_t *v) {
    value_t a, b;
    error_t err;
    int r, x, y;
    const const_t *c;
    switch (e->type) {
    case EXPR_LITERAL:
        *v = val_copy(&e->literal);
        return 1;
    case EXPR_VARIABLE:
        if (!(c = const_find(p, e->var.name)) || !c->known) return 0;
        *v = val_copy(&c->v);
        return 1;
    case EXPR_UNARY:
        if ((r = const_fold(p, e->unary.operand, &a)) <= 0) return r;
        if (a.type == VAL_STRING) { val_clear(&a); return 0; }
        if (e->unary.op == OP_NEG) err = val_neg(&a, v);
        else err = val_not(&a, v);
        break;
    case EXPR_COMPARE: case EXPR_BINARY: {
        int cmp = e->type == EXPR_COMPARE;
        if ((r = const_fold(p, cmp ? e->compare.left : e->binary.left, &a)) <= 0) return r;
        if ((r = const_fold(p, cmp ? e->compare.right : e->binary.right, &b)) <= 0) { val_clear(&a); return r; }
        if (cmp ? (a.type == VAL_STRING) != (b.type == VAL_STRING) : a.type == VAL_STRING || b.type == VAL_STRING) {
            val_clear(&a);
            val_clear(&b);
            return 0;
        }
        if (cmp) {
            err = val_compare(&a, &b, &x);
            switch (e->compare.op) {
            case CMP_EQ: r = x == 0; break;
            case CMP_NE: r = x != 0; break;
            case CMP_LT: r = x < 0; break;
            case CMP_GT: r = x > 0; break;
            case CMP_LE: r = x <= 0; break;
            default:     r = x >= 0; break;
            }
            *v = val_integer(r ? -1 : 0);
            val_clear(&a);
            val_clear(&b);
            break;
        }
        switch (e->binary.op) {
        case OP_ADD:  err = val_add(&a, &b, v); break;
        case OP_SUB:  err = val_sub(&a, &b, v); break;
        case OP_MUL:  err = val_mul(&a, &b, v); break;
        case OP_DIV:  err = val_div(&a, &b, v); break;
        case OP_IDIV: err = val_idiv(&a, &b, v); break;
        case OP_MOD:  err = val_mod(&a, &b, v); break;
        case OP_POW:  err = val_pow(&a, &b, v); break;
        case OP_AND: case OP_OR: case OP_XOR: case OP_IMP: case OP_EQV:
            err = val_logic(e->binary.op, &a, &b, v);
            break;
        default:      return 0;
        }
        break;
    }
    default:
        return 0;
    }
    if (err == ERR_NONE && (err = val_check_range(v)) == ERR_NONE) return 1;
    parser_error(p, err);
    return -1;
}

/* e has a ^ in it, which no CONST's value may (QB: "Illegal function call") */
static int const_pow(const expr_t *e) {
    switch (e->type) {
    case EXPR_UNARY: return const_pow(e->unary.operand);
    case EXPR_COMPARE: return const_pow(e->compare.left) || const_pow(e->compare.right);
    case EXPR_BINARY: return e->binary.op == OP_POW || const_pow(e->binary.left) || const_pow(e->binary.right);
    default: return 0;
    }
}

/* a DIM's bound, its number when it is made of CONSTs */
static expr_t *bound_fold(parser_t *p, expr_t *e) {
    value_t v;
    expr_t *lit;
    int r;
    if (!e || e->type == EXPR_LITERAL) return e;
    if ((r = const_fold(p, e, &v)) == 0) return e;
    if (r > 0 && v.type != VAL_STRING && (lit = expr_literal(v, e->line))) { expr_free(e); return lit; }
    if (r > 0) { val_clear(&v); return e; }
    expr_free(e);
    return NULL;
}

/* a CONST read: v its value, or NULL when only the run will tell */
static void const_note(parser_t *p, const char *name, const value_t *v) {
    const_t *c;
    if (p->nconsts == p->capconsts) {
        int cap = p->capconsts ? p->capconsts * 2 : 64;
        c = realloc(p->consts, (size_t)cap * sizeof *c);
        if (!c) { parser_error(p, ERR_OUT_OF_MEMORY); return; }
        p->consts = c;
        p->capconsts = cap;
    }
    c = &p->consts[p->nconsts++];
    ast_name_copy(c->name, name);
    if ((c->known = v != NULL)) c->v = val_copy(v);
}

/* a bound of a static DIM: numbers and CONSTs, joined by operators */
static int bound_const(parser_t *p, const expr_t *e) {
    if (!e) return 1;
    switch (e->type) {
    case EXPR_LITERAL: return e->literal.type != VAL_STRING;
    case EXPR_VARIABLE:
        return const_find(p, e->var.name) != NULL;
    case EXPR_UNARY: return bound_const(p, e->unary.operand);
    case EXPR_BINARY: return bound_const(p, e->binary.left) && bound_const(p, e->binary.right);
    default: return 0;
    }
}

/* CONST a = e [, b = e ...]: one statement per name, chained */
static stmt_t *parse_const(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    stmt_t *head = NULL, *tail = NULL;
    lexer_skip(&p->lex); /* consume CONST */
    do {
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(head); return NULL;
        }
        token_t name = lexer_next(&p->lex);
        if (!expect(p, TOK_EQ)) { stmt_free(head); return NULL; }
        expr_t *val = parse_expr(p);
        if (!val) { stmt_free(head); return NULL; }
        /* its type its suffix's, else its value's, whatever the DEFtype */
        value_t v;
        int known = const_fold(p, val, &v), type = name.suffix ? (int)type_from_suffix(name.suffix) : -1;
        if (const_pow(val)) lexer_note(&p->lex, "const-value", "CONST %s's value has a ^", name.text);
        if (known > 0) {
            error_t err;
            if (type < 0) type = v.type;
            if ((err = val_coerce(&v, (val_type_t)type)) != ERR_NONE) { parser_error(p, err); known = -1; }
            else {
                if (v.type == VAL_SINGLE) v = val_single(single_round(v.dval));
                expr_t *lit = expr_literal(v, val->line);
                if (lit) { expr_free(val); val = lit; }
            }
        }
        if (known < 0) { expr_free(val); stmt_free(head); return NULL; }
        const const_t *seen;
        decl_t *d = decl_as(p, &name, type, 0);
        if (d && d->type >= 0 && (seen = const_find(p, d->name)) && seen < &p->consts[p->scope_consts]) {
            own_spelling(d->name, d->key, d->type);     /* (over the main program's, which it was till here) */
            ast_name_copy(name.text, d->name);
        }
        if (d) {
            d->shared = p->scope < 0 && !p->in_def_fn;
            d->constant = 1;
        }
        const_note(p, name.text, known ? &v : NULL);
        if (known) val_clear(&v);
        stmt_t *s = stmt_const(name.text, var_type_from_name(name.text), val, line);
        if (!s) { stmt_free(head); return NULL; }
        stmt_append(&head, &tail, s);
    } while (lexer_match(&p->lex, TOK_COMMA));
    return head;
}

static int list_name(parser_t *p, stmt_t *s, int shared);

static stmt_t *parse_shared(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    if (p->in_def_fn) { parser_error_detail(p, ERR_SYNTAX, "SHARED in a DEF FN"); return NULL; }
    lexer_skip(&p->lex); /* consume SHARED */
    if (p->scope < 0) lexer_note(&p->lex, "not-in-main", "%s outside a SUB or FUNCTION", "SHARED");
    stmt_t *s = stmt_shared(line);
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
    }
    do {
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        if (!list_name(p, s, 1)) { stmt_free(s); return NULL; }
    } while (lexer_match(&p->lex, TOK_COMMA));
    return s;
}

static int as_type(const char *name, val_type_t *t);
static int parse_fixlen(parser_t *p);
static int same_bare(const char *a, const char *b);

/* COMMON SHARED's a() [AS type], into s (a SHARED list): its type kept
 * for its DIM (p->commons) when AS gives one */
static int common_array(parser_t *p, stmt_t *s, int shared, common_as_t *as) {
    token_t t = lexer_next(&p->lex);
    char a[68];
    int depth = 0;
    expect(p, TOK_LPAREN);              /* (a number of dimensions, in some BASICs: passed over) */
    while (!lexer_check(&p->lex, TOK_EOF) && !(depth == 0 && lexer_check(&p->lex, TOK_RPAREN))) {
        if (lexer_check(&p->lex, TOK_LPAREN)) depth++;
        if (lexer_check(&p->lex, TOK_RPAREN)) depth--;
        lexer_skip(&p->lex);
    }
    if (!expect(p, TOK_RPAREN)) return 0;
    if (lexer_match(&p->lex, TOK_AS)) {
        token_t tn;
        val_type_t ty;
        int fixlen = 0;
        if (!lexer_check(&p->lex, TOK_IDENT)) { parser_error(p, ERR_SYNTAX); return 0; }
        tn = lexer_next(&p->lex);
        if (!as_type(tn.text, &ty)) ty = VAL_RECORD;
        else if (ty == VAL_STRING && (fixlen = parse_fixlen(p)) < 0) return 0;
        decl_t *d = decl_as(p, &t, ty, 1);
        if (d) d->shared = (unsigned char)shared;
        if (as) {
            as->type = ty;
            as->fixlen = fixlen;
            ast_name_copy(as->rec, ty == VAL_RECORD ? tn.text : "");
        }
        if (p->ncommons < 64) {
            ast_name_copy(p->commons[p->ncommons].name, t.text);
            p->commons[p->ncommons].type = ty;
            ast_name_copy(p->commons[p->ncommons].rec, ty == VAL_RECORD ? tn.text : "");
            p->commons[p->ncommons++].fixlen = fixlen;
        }
    } else
        canon_name(p, &t, 1);
    snprintf(a, sizeof a, "%s()", t.text);
    if (s) stmt_shared_add(s, a, 0);
    return 1;
}

/* room for one more of a list of n arguments or parameters (QBasic's most is 60) */
static int room_for(parser_t *p, int n) {
    if (n < 16) return 1;
    parser_error_detail(p, ERR_SYNTAX, "more than 16 arguments or parameters");
    return 0;
}

/* a SHARED or STATIC list's name: NAME, or an array's NAME(), either
 * with AS a type */
static int list_name(parser_t *p, stmt_t *s, int shared) {
    stmt_t *dim = NULL;
    int astype = 0;
    token_t t = lexer_next(&p->lex);
    int arr = lexer_match(&p->lex, TOK_LPAREN);
    const decl_t *d = shared ? decl_main(p, &t, arr) : NULL;
    char key[64], name[64];
    if (arr && !expect(p, TOK_RPAREN)) return 0;
    if (lexer_match(&p->lex, TOK_AS)) {
        token_t tn = lexer_next(&p->lex);
        val_type_t ty = VAL_RECORD;
        if (tn.type != TOK_IDENT) { parser_error(p, ERR_SYNTAX); return 0; }
        int rec = !as_type(tn.text, &ty), fixlen = ty == VAL_STRING ? parse_fixlen(p) : 0;
        if (fixlen < 0) return 0;
        as_suffix_note(p, &t);
        if (shared && (!d || d->type != (ty == VAL_RECORD ? -1 : (int)ty)))     /* (QB: "AS clause required on first declaration") */
            lexer_note(&p->lex, "as-required", "SHARED %s AS a type the main program does not give it", t.text);
        decl_as(p, &t, ty, arr);
        if (!shared && !rec) hide_func(p, &t);
        if (!shared && !arr && rec) {   /* STATIC r AS a TYPE: r STATIC, then its DIM */
            dim = stmt_dim_as_type(t.text, tn.text, s->line);
            record_note(p, t.text);
        } else if (!shared && !arr && fixlen && (dim = stmt_alloc(STMT_DIM_SCALAR, s->line))) {
            ast_name_copy(dim->dim_scalar.name, t.text);
            dim->dim_scalar.scalar_type = ty;
            dim->dim_scalar.typed = dim->dim_scalar.as = 1;
            dim->dim_scalar.fixlen = fixlen;
        }
        if (dim) {
            stmt_t *e = s;
            while (e->next) e = e->next;
            e->next = dim;
        }
        if (ty != VAL_RECORD) astype = ty + 1;
    } else if (d && !d->shared) {       /* (the main program's, whose AS QBasic wants here too) */
        decl_t *own;
        lexer_note(&p->lex, "as-required", "SHARED %s without the AS the main program has", t.text);
        ast_name_copy(key, d->key);
        ast_name_copy(name, d->name);
        ast_name_copy(t.text, name);
        if ((own = decl_add(p, key, name, d->type, arr))) own->as = 1;
    } else if (shared || is_record_name(p, t.text)) {
        canon_name(p, &t, arr);
        if (shared && !arr && const_find(p, t.text))    /* (QB: "Duplicate definition") */
            lexer_note(&p->lex, "dim-twice", "SHARED %s, a CONST", t.text);
    }
    else {
        decl_own(p, &t, arr);
        if (!shared) hide_func(p, &t);
    }
    if (arr) {
        char a[68];
        snprintf(a, sizeof a, "%s()", t.text);
        stmt_shared_add(s, a, astype);
    } else
        stmt_shared_add(s, t.text, astype);
    return 1;
}

/* AS INTEGER | LONG | SINGLE | DOUBLE | STRING: 1 with *t set, or 0
 * when the name is none of them */
static int as_type(const char *name, val_type_t *t) {
    if (strcmp(name, "INTEGER") == 0) *t = VAL_INTEGER;
    else if (strcmp(name, "LONG") == 0) *t = VAL_LONG;
    else if (strcmp(name, "SINGLE") == 0) *t = VAL_SINGLE;
    else if (strcmp(name, "DOUBLE") == 0) *t = VAL_DOUBLE;
    else if (strcmp(name, "STRING") == 0) *t = VAL_STRING;
    else return 0;
    return 1;
}

/* A SUB's or FUNCTION's parameters, if there is a list:
 * ( [BYVAL|BYREF] name[()] [AS type], ... ) */
static int parse_params(parser_t *p, stmt_t *s) {
    if (!lexer_match(&p->lex, TOK_LPAREN)) return 1;
    if (!lexer_check(&p->lex, TOK_RPAREN)) {
        do {
            if (lexer_check(&p->lex, TOK_IDENT) &&
                (strcmp(lexer_peek(&p->lex)->text, "BYVAL") == 0 ||
                 strcmp(lexer_peek(&p->lex)->text, "BYREF") == 0)) {
                lexer_note(&p->lex, "not-qb", "%s in a list of parameters", lexer_peek(&p->lex)->text);
                lexer_skip(&p->lex);
            }
            token_t param = lexer_next(&p->lex);
            int arr = 0;
            /* name(): an array, the caller's */
            if (lexer_match(&p->lex, TOK_LPAREN)) {
                lexer_match(&p->lex, TOK_INTEGER_LIT);      /* (how many dimensions: QBasic does not look) */
                if (!expect(p, TOK_RPAREN)) return 0;
                if (s->proc_def.nparams < 16) s->proc_def.param_arrays |= 1u << s->proc_def.nparams;
                arr = 1;
            }
            val_type_t ptype;
            if (lexer_match(&p->lex, TOK_AS)) {
                token_t tn = lexer_next(&p->lex);
                ptype = var_type_from_name(param.text);
                as_suffix_note(p, &param);
                if (!as_type(tn.text, &ptype)) {            /* (a record, by reference) */
                    int k = s->proc_def.nparams;
                    record_note(p, param.text);
                    decl_as(p, &param, VAL_RECORD, arr);
                    if (arr) ptype = VAL_RECORD;            /* (an array of them: its elements') */
                    if (k < 16 && (s->proc_def.param_recs ||
                                   (s->proc_def.param_recs = calloc(16, sizeof *s->proc_def.param_recs))))
                        ast_name_copy(s->proc_def.param_recs[k], tn.text);
                } else { decl_as(p, &param, ptype, arr); hide_func(p, &param); }
            } else {
                decl_own(p, &param, arr);
                ptype = var_type_from_name(param.text);
                hide_func(p, &param);
            }
            if (!room_for(p, s->proc_def.nparams)) return 0;
            stmt_proc_add_param(s, param.text, ptype);
        } while (lexer_match(&p->lex, TOK_COMMA));
    }
    return expect(p, TOK_RPAREN);
}

/* a SUB or FUNCTION begun in a DEF FN: it was never ended */
static int no_end_def(parser_t *p) {
    if (!p->in_def_fn) return 0;
    parser_error_detail(p, ERR_SYNTAX, "DEF without END DEF");
    return 1;
}

/* what SUB, FUNCTION and the module's own statements are refused: a place
 * in a procedure (QB: "Illegal in procedure or DEF FN") */
static void module_only(parser_t *p, const char *what) {
    if (p->in_proc || p->in_def_fn) lexer_note(&p->lex, "not-in-proc", "%s in a procedure", what);
}

/* Parse SUB name(params) ... END SUB */
static stmt_t *parse_sub(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, outer = p->in_proc;
    if (no_end_def(p)) return NULL;
    module_only(p, "SUB");
    must_lead(p, leads_line(p, 3), line, "SUB");
    lexer_skip(&p->lex); /* consume SUB */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    token_t name = lexer_next(&p->lex);
    if (name.suffix) lexer_note(&p->lex, "name", "SUB %s: a SUB's name has no suffix", name.text);
    stmt_t *s = stmt_proc_def(STMT_SUB_DEF, name.text, line);
    int decl_mark = p->ndecls;
    int const_mark = p->nconsts;

    p->scope = decl_mark;
    p->scope_consts = const_mark;
    if (!parse_params(p, s)) { stmt_free(s); return NULL; }
    s->proc_def.is_static = lexer_match(&p->lex, TOK_STATIC);

    p->in_proc = 1;
    stmt_t *body = parse_block(p, BLK_END_SUB);
    p->in_proc = outer;
    block_unended(p, line, "SUB without END SUB");
    p->ndecls = decl_mark;              /* (its CONSTs and AS names its own) */
    p->scope = -1;
    p->scope_consts = 0;
    p->nconsts = const_mark;
    stmt_proc_set_body(s, body);
    return s;
}

/* Parse FUNCTION name(params) ... END FUNCTION */
static stmt_t *parse_function(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, outer = p->in_proc;
    if (no_end_def(p)) return NULL;
    module_only(p, "FUNCTION");
    must_lead(p, leads_line(p, 8), line, "FUNCTION");
    lexer_skip(&p->lex); /* consume FUNCTION */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    token_t name = lexer_next(&p->lex);
    func_name(p, &name);
    stmt_t *s = stmt_proc_def(STMT_FUNC_DEF, name.text, line);
    int decl_mark = p->ndecls;
    int const_mark = p->nconsts;
    char func_now[64];
    bare_name(name.text, func_now);
    p->func_now = func_now;
    s->proc_def.return_type = var_type_from_name(name.text);
    p->scope = decl_mark;
    p->scope_consts = const_mark;

    if (!parse_params(p, s)) { stmt_free(s); return NULL; }
    for (int i = 0; i < s->proc_def.nparams; i++)
        if (same_bare(s->proc_def.params[i], s->proc_def.name)) {
            parser_error_detail(p, ERR_SYNTAX, "a parameter with its FUNCTION's name");
            stmt_free(s);
            return NULL;
        }
    s->proc_def.is_static = lexer_match(&p->lex, TOK_STATIC);

    p->in_proc = 2;
    stmt_t *body = parse_block(p, BLK_END_FUNC);
    p->in_proc = outer;
    p->func_now = NULL;
    block_unended(p, line, "FUNCTION without END FUNCTION");
    p->ndecls = decl_mark;              /* (its CONSTs and AS names its own) */
    p->scope = -1;
    p->scope_consts = 0;
    p->nconsts = const_mark;
    stmt_proc_set_body(s, body);
    return s;
}

/* name (NAME() for an array) is procedure def's own: a parameter, or in a
 * STATIC, SHARED or CONST of its body */
static int is_own_name(const stmt_t *def, const char *name) {
    for (int i = 0; i < def->proc_def.nparams; i++)
        if (strcmp(def->proc_def.params[i], name) == 0) return 1;
    for (const stmt_t *s = def->proc_def.body; s; s = s->next) {
        if (s->type == STMT_CONST && strcmp(s->const_stmt.name, name) == 0) return 1;
        if (s->type == STMT_SHARED || s->type == STMT_STATIC)
            for (int i = 0; i < s->shared.nvars; i++)
                if (strcmp(s->shared.varnames[i], name) == 0) return 1;
    }
    return 0;
}

/* DEF FNname[(params)] = expr, or, with no =, the statements to END DEF: a
 * FUNCTION (is_def_fn) whose names are the main program's, as def_fns sets
 * it up once the program is read */
static stmt_t *parse_def_fn(parser_t *p, int line) {
    token_t fname = lexer_next(&p->lex);
    stmt_t *s, *f;
    int decl_mark = p->ndecls, const_mark = p->nconsts;
    canon_tok(p, &fname);
    if (p->in_def_fn) { parser_error_detail(p, ERR_SYNTAX, "DEF FN inside a DEF FN"); return NULL; }
    s = stmt_alloc(STMT_DEF_FN, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    ast_name_copy(s->def_fn.name, fname.text);
    if (lexer_match(&p->lex, TOK_LPAREN)) {
        if (!lexer_check(&p->lex, TOK_RPAREN)) {
            do {
                token_t param, tn;
                val_type_t ty;
                if (!lexer_check(&p->lex, TOK_IDENT)) goto syntax;
                param = lexer_next(&p->lex);
                if (lexer_match(&p->lex, TOK_AS)) {
                    if (!lexer_check(&p->lex, TOK_IDENT)) goto syntax;
                    tn = lexer_next(&p->lex);
                    if (!as_type(tn.text, &ty)) {
                        parser_error_detail(p, ERR_SYNTAX, "Expected INTEGER, LONG, SINGLE, DOUBLE or STRING");
                        goto fail;
                    }
                    decl_as(p, &param, ty, 0);
                } else {
                    decl_own(p, &param, 0);
                    ty = var_type_from_name(param.text);
                }
                if (!stmt_def_fn_add_param(s, param.text, ty)) goto syntax;
            } while (lexer_match(&p->lex, TOK_COMMA));
        }
        if (!expect(p, TOK_RPAREN)) goto fail;
    }
    if (lexer_match(&p->lex, TOK_EQ)) {
        s->def_fn.body = parse_expr(p);
        p->ndecls = decl_mark;
        if (!s->def_fn.body) goto fail;
        return s;
    }
    if (!at_stmt_end(p)) { expect(p, TOK_EQ); goto fail; }
    if (p->blocks) {
        parser_error_detail(p, ERR_SYNTAX, "a DEF FN of several lines inside a block or a procedure");
        goto fail;
    }
    if (!(f = stmt_proc_def(STMT_FUNC_DEF, s->def_fn.name, line))) { parser_error(p, ERR_OUT_OF_MEMORY); goto fail; }
    f->proc_def.is_def_fn = 1;
    f->proc_def.return_type = var_type_from_name(s->def_fn.name);
    for (int i = 0; i < s->def_fn.nparams; i++)
        stmt_proc_add_param(f, s->def_fn.params[i], s->def_fn.param_types[i]);
    stmt_free(s);
    s = f;
    p->in_def_fn = 1;
    stmt_proc_set_body(s, parse_block(p, BLK_END_DEF));
    p->in_def_fn = 0;
    block_unended(p, line, "DEF without END DEF");
    p->nconsts = const_mark;            /* (its CONSTs and its parameters' AS its own) */
    if (p->error != ERR_NONE) goto fail;
    {                                   /* (what it DIMs AS is the main program's: those names stay) */
        int n = p->ndecls;
        p->ndecls = decl_mark;
        for (int i = decl_mark; i < n; i++) {
            char a[68];
            snprintf(a, sizeof a, p->decls[i].array ? "%s()" : "%s", p->decls[i].name);
            if (!is_own_name(s, a)) memmove(&p->decls[p->ndecls++], &p->decls[i], sizeof p->decls[0]);
        }
    }
    return s;
syntax:
    parser_error(p, ERR_SYNTAX);
fail:
    p->ndecls = decl_mark;
    stmt_free(s);
    return NULL;
}

/* Parse CALL sub(args) */
static stmt_t *parse_call(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume CALL */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    token_t name = lexer_next(&p->lex);
    stmt_t *s = stmt_call(name.text, line);
    if (lexer_match(&p->lex, TOK_LPAREN)) {
        if (!lexer_check(&p->lex, TOK_RPAREN)) {
            expr_t *arg = parse_expr(p);
            if (!arg) { stmt_free(s); return NULL; }
            stmt_call_add_arg(s, arg);
            while (lexer_match(&p->lex, TOK_COMMA)) {
                arg = parse_expr(p);
                if (!arg) { stmt_free(s); return NULL; }
                if (!room_for(p, s->call_stmt.nargs)) { expr_free(arg); stmt_free(s); return NULL; }
                stmt_call_add_arg(s, arg);
            }
        } else
            lexer_note(&p->lex, "empty-parens", "CALL %s() with nothing in the parentheses", name.text);
        expect(p, TOK_RPAREN);
    }
    return s;
}

/* DECLARE SUB | FUNCTION name [([BYVAL | SEG] name[()] [AS type | ANY], ...)]:
 * nothing to run; kept for the checker, which holds it to the definition */
static stmt_t *parse_declare(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, fn;
    stmt_t *s;
    token_t t;
    module_only(p, "DECLARE");
    lexer_skip(&p->lex); /* consume DECLARE */
    fn = lexer_check(&p->lex, TOK_FUNCTION);
    if (!fn && !lexer_check(&p->lex, TOK_SUB)) {
        parser_error_detail(p, ERR_SYNTAX, "Expected SUB or FUNCTION after DECLARE");
        return NULL;
    }
    lexer_skip(&p->lex);
    if (!lexer_check(&p->lex, TOK_IDENT)) { parser_error(p, ERR_SYNTAX); return NULL; }
    t = lexer_next(&p->lex);
    if (fn) func_name(p, &t);
    else if (t.suffix) lexer_note(&p->lex, "name", "SUB %s: a SUB's name has no suffix", t.text);
    if (!(s = stmt_proc_def(STMT_DECLARE, t.text, line))) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->proc_def.declares = (unsigned char)(fn ? 2 : 1);
    s->proc_def.no_list = !lexer_match(&p->lex, TOK_LPAREN);
    if (s->proc_def.no_list || lexer_match(&p->lex, TOK_RPAREN)) return s;
    do {
        int k = s->proc_def.nparams;
        val_type_t type;
        token_t tn;
        if (lexer_check(&p->lex, TOK_IDENT)) {
            const char *w = lexer_peek(&p->lex)->text;
            if (strcmp(w, "BYVAL") == 0 || strcmp(w, "BYREF") == 0) lexer_note(&p->lex, "not-qb", "%s in a DECLARE", w);
            if (strcmp(w, "BYVAL") == 0 || strcmp(w, "BYREF") == 0 || strcmp(w, "SEG") == 0) lexer_skip(&p->lex);
        }
        if (!lexer_check(&p->lex, TOK_IDENT) && !lexer_check(&p->lex, TOK_NAME)) goto syntax;
        if (!room_for(p, k)) { stmt_free(s); return NULL; }
        t = lexer_next(&p->lex);
        if (lexer_match(&p->lex, TOK_LPAREN)) {
            lexer_match(&p->lex, TOK_INTEGER_LIT);
            if (!lexer_match(&p->lex, TOK_RPAREN)) goto syntax;
            s->proc_def.param_arrays |= 1u << k;
        }
        type = t.suffix ? type_from_suffix(t.suffix)
             : t.text[0] >= 'A' && t.text[0] <= 'Z' ? p->deftype[t.text[0] - 'A'] : VAL_SINGLE;
        if (lexer_match(&p->lex, TOK_AS)) {
            as_suffix_note(p, &t);
            if (!lexer_check(&p->lex, TOK_IDENT)) goto syntax;
            tn = lexer_next(&p->lex);
            if (strcmp(tn.text, "ANY") == 0) s->proc_def.any |= 1u << k;
            else if (!as_type(tn.text, &type)) {
                type = VAL_RECORD;
                if (!s->proc_def.param_recs) s->proc_def.param_recs = calloc(16, sizeof *s->proc_def.param_recs);
                if (s->proc_def.param_recs) ast_name_copy(s->proc_def.param_recs[k], tn.text);
            } else if (type == VAL_STRING && lexer_check(&p->lex, TOK_STAR)) {
                lexer_note(&p->lex, "not-qb", "a parameter AS STRING * %s", "n");
                if (parse_fixlen(p) < 0) { stmt_free(s); return NULL; }
            }
        }
        stmt_proc_add_param(s, t.text, type);
    } while (lexer_match(&p->lex, TOK_COMMA));
    if (expect(p, TOK_RPAREN)) return s;
    stmt_free(s);
    return NULL;
syntax:
    parser_error(p, ERR_SYNTAX);
    stmt_free(s);
    return NULL;
}

/* Parse implicit call: ident arg1, arg2, ... */
static stmt_t *parse_implicit_call(parser_t *p, const char *name, int line) {
    stmt_t *s = stmt_call(name, line);
    if (!at_stmt_end(p)) {
        expr_t *arg = parse_expr(p);
        if (!arg) { stmt_free(s); return NULL; }
        stmt_call_add_arg(s, arg);
        while (lexer_match(&p->lex, TOK_COMMA)) {
            arg = parse_expr(p);
            if (!arg) { stmt_free(s); return NULL; }
            if (!room_for(p, s->call_stmt.nargs)) { expr_free(arg); stmt_free(s); return NULL; }
            stmt_call_add_arg(s, arg);
        }
    }
    return s;
}

/* --- Stage 3 parsing --- */

static stmt_t *parse_dim_one(parser_t *p, int is_redim, int preserve, int shared, int line);

/* after AS STRING: * n, a fixed-length string's length (a number or an
 * integer CONST, 1 to 32767); 0 when there is none, -1 (an error set) when it is wrong */
static int parse_fixlen(parser_t *p) {
    if (!lexer_match(&p->lex, TOK_STAR)) return 0;
    expr_t *e = parse_expr(p);
    int n = 0;
    if (!e) return -1;
    if (e->type == EXPR_VARIABLE) {
        const const_t *c = const_find(p, e->var.name);
        if (c && c->known && (c->v.type == VAL_INTEGER || c->v.type == VAL_LONG)) {
            expr_free(e);
            e = expr_literal(c->v, lexer_peek(&p->lex)->line);
            if (!e) { parser_error(p, ERR_OUT_OF_MEMORY); return -1; }
        }
    }
    if (e->type != EXPR_LITERAL || e->literal.type == VAL_STRING ||
        val_to_integer(&e->literal, &n) != ERR_NONE || n < 1 || n > 32767) {
        expr_free(e);
        parser_error_detail(p, ERR_SYNTAX, "Expected a length after STRING *");
        return -1;
    }
    expr_free(e);
    return n;
}

/* DIM t in a procedure that sees another, SHARED or a CONST (QB:
 * "Duplicate definition") */
static void seen_note(parser_t *p, const token_t *t) {
    int other;
    const decl_t *d = decl_find(p, t, 0, &other);
    if (((d && d->as) || other) && !is_record_name(p, t->text))
        lexer_note(&p->lex, "dim-twice", "DIM %s in a procedure that sees another", t->text);
}

static int same_bare(const char *a, const char *b) {
    char ka[64], kb[64];
    bare_name(a, ka);
    bare_name(b, kb);
    return strcmp(ka, kb) == 0;
}

/* DIM a(...) [, b(...) ...]: one statement per name, chained */
static stmt_t *parse_dim_or_redim(parser_t *p, int is_redim) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume DIM or REDIM */

    int preserve = 0;
    if (is_redim && lexer_check(&p->lex, TOK_IDENT)) {
        /* Check for PRESERVE (not a keyword, context-sensitive) */
        if (strcmp(lexer_peek(&p->lex)->text, "PRESERVE") == 0) {
            lexer_note(&p->lex, "not-qbasic", "REDIM %s, not QBasic's", "PRESERVE");
            lexer_skip(&p->lex);
            preserve = 1;
        }
    }
    /* DIM SHARED: the main program's, seen in every SUB and FUNCTION */
    int shared = lexer_match(&p->lex, TOK_SHARED);
    stmt_t *head = NULL, *tail = NULL;
    if (shared && p->scope >= 0) lexer_note(&p->lex, "not-in-proc", "%s SHARED in a SUB or FUNCTION", is_redim ? "REDIM" : "DIM");
    if (shared && p->in_def_fn) { parser_error_detail(p, ERR_SYNTAX, "DIM SHARED in a DEF FN"); return NULL; }
    do {
        stmt_t *s = parse_dim_one(p, is_redim, preserve, shared, line);
        if (!s) { stmt_free(head); return NULL; }
        stmt_append(&head, &tail, s);
    } while (lexer_match(&p->lex, TOK_COMMA));
    return head;
}

static stmt_t *parse_dim_one(parser_t *p, int is_redim, int preserve, int shared, int line) {
    int dynamic = p->lex.dynamic;       /* (as it stands here: a '$STATIC after this DIM on its line is later) */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error_detail(p, ERR_SYNTAX, "Expected variable name after DIM"); return NULL;
    }
    token_t name = lexer_next(&p->lex);

    /* DIM [SHARED] X: a variable, its type its name's */
    if (!is_redim && !lexer_check(&p->lex, TOK_AS) && !lexer_check(&p->lex, TOK_LPAREN)) {
        if (p->scope < 0) canon_name(p, &name, 0);
        else {
            seen_note(p, &name);
            if (!is_record_name(p, name.text)) decl_own(p, &name, 0);
        }
        stmt_t *s = stmt_alloc(STMT_DIM_SCALAR, line);
        size_t n = strlen(name.text);
        if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
        strncpy(s->dim_scalar.name, name.text, 63);
        s->dim_scalar.name[63] = '\0';
        s->dim_scalar.scalar_type = var_type_from_name(name.text);
        s->dim_scalar.typed = n && strchr("$%&#!", name.text[n - 1]) != NULL;
        s->dim_scalar.shared = shared;
        return s;
    }

    /* DIM var AS TypeName (no parens — user-defined type) */
    if (lexer_check(&p->lex, TOK_AS)) {
        as_suffix_note(p, &name);
        if (p->scope >= 0) seen_note(p, &name);
        lexer_skip(&p->lex);
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); return NULL;
        }
        token_t tname = lexer_next(&p->lex);
        /* Check if it's a primitive type name — declare scalar variable */
        val_type_t st;
        if (as_type(tname.text, &st)) {
            stmt_t *s = stmt_alloc(STMT_DIM_SCALAR, line);
            decl_t *d = s ? decl_as(p, &name, st, 0) : NULL;
            if (!s || !d) { stmt_free(s); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            d->shared = shared && p->scope < 0;
            s->dim_scalar.as = 1;
            strncpy(s->dim_scalar.name, name.text, 63);
            s->dim_scalar.name[63] = '\0';
            s->dim_scalar.scalar_type = st;
            s->dim_scalar.typed = 1;
            s->dim_scalar.shared = shared;
            if (st == VAL_STRING &&
                (s->dim_scalar.fixlen = parse_fixlen(p)) < 0) {
                stmt_free(s);
                return NULL;
            }
            return s;
        }
        decl_t *rd = decl_as(p, &name, VAL_RECORD, 0);
        if (rd) rd->shared = shared && p->scope < 0;
        stmt_t *rs = stmt_dim_as_type(name.text, tname.text, line);
        if (rs) rs->dim_as_type.shared = shared;
        record_note(p, name.text);
        return rs;
    }

    if (!expect(p, TOK_LPAREN)) return NULL;

    /* each dimension's upper bound, or lo TO hi */
    expr_t *dims[8], *lower[8];
    int ndims = 0;
    do {
        if (ndims >= 8) {
            parser_error(p, ERR_SYNTAX);
            for (int i = 0; i < ndims; i++) { expr_free(dims[i]); expr_free(lower[i]); }
            return NULL;
        }
        lower[ndims] = NULL;
        dims[ndims] = parse_expr(p);
        if (dims[ndims] && lexer_match(&p->lex, TOK_TO)) {
            lower[ndims] = dims[ndims];
            dims[ndims] = parse_expr(p);
        }
        if (!is_redim) {                    /* (a bound of CONSTs: its number, for a static array) */
            dims[ndims] = bound_fold(p, dims[ndims]);
            lower[ndims] = bound_fold(p, lower[ndims]);
        }
        if (!dims[ndims]) {
            expr_free(lower[ndims]);
            for (int i = 0; i < ndims; i++) { expr_free(dims[i]); expr_free(lower[i]); }
            return NULL;
        }
        ndims++;
    } while (lexer_match(&p->lex, TOK_COMMA));

    if (!expect(p, TOK_RPAREN)) {
        for (int i = 0; i < ndims; i++) { expr_free(dims[i]); expr_free(lower[i]); }
        return NULL;
    }

    /* Default type from name suffix */
    val_type_t type = var_type_from_name(name.text);
    size_t nlen = strlen(name.text);
    int typed = nlen && strchr("$%&#!", name.text[nlen - 1]) != NULL;

    /* Optional AS INTEGER/DOUBLE/STRING, or AS a TYPE */
    token_t tn;
    int rec = 0, fixlen = 0, typed_as = 0, as_missing = 0;
    if (lexer_match(&p->lex, TOK_AS)) {
        typed_as = 1;
        typed = 1;
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX);
            for (int i = 0; i < ndims; i++) expr_free(dims[i]);
            return NULL;
        }
        tn = lexer_next(&p->lex);
        if (!as_type(tn.text, &type)) {
            type = VAL_RECORD;              /* an array of records */
            rec = 1;
        } else if (type == VAL_STRING && (fixlen = parse_fixlen(p)) < 0) {
            for (int i = 0; i < ndims; i++) { expr_free(dims[i]); expr_free(lower[i]); }
            return NULL;
        }
    }

    if (typed_as) {
        decl_t *d;
        as_suffix_note(p, &name);
        if ((d = decl_as(p, &name, type, 1))) d->shared = shared && p->scope < 0;
    } else canon_name(p, &name, 1);
    if (!typed_as) type = var_type_from_name(name.text);
    /* COMMON SHARED a() AS type: a REDIM without AS takes its type; a
     * DIM must say AS again (QBasic: "AS clause required"), the same type
     * ("Duplicate definition" else) -- the checker's, as_missing 1 or 2 */
    for (int i = 0; i < p->ncommons; i++)
        if (strcmp(p->commons[i].name, name.text) == 0 || (typed_as && same_bare(p->commons[i].name, name.text))) {
            if (typed_as) {
                if ((int)type != p->commons[i].type || fixlen != p->commons[i].fixlen ||
                    (rec && strcmp(tn.text, p->commons[i].rec) != 0))
                    as_missing = 2;
                continue;
            }
            type = (val_type_t)p->commons[i].type;
            typed = 1;
            fixlen = p->commons[i].fixlen;
            if (type == VAL_RECORD) { rec = 1; ast_name_copy(tn.text, p->commons[i].rec); }
            if (!is_redim) as_missing = 1;
        }
    stmt_t *s = stmt_dim(name.text, type, dims, ndims, is_redim, preserve, line);
    if (s && rec)
        ast_name_copy(s->dim_stmt.rec_type, tn.text);
    if (s) s->dim_stmt.fixlen = fixlen;
    if (s) {
        s->dim_stmt.const_bounds = !is_redim && !dynamic;
        for (int i = 0; i < p->ncommon_arrays; i++)     /* (after its COMMON, QBasic makes it as it runs) */
            if (strcmp(p->common_arrays[i], name.text) == 0) s->dim_stmt.const_bounds = 0;
        for (int i = 0; i < ndims; i++) {
            s->dim_stmt.lower[i] = lower[i];
            if (!bound_const(p, dims[i]) || !bound_const(p, lower[i])) s->dim_stmt.const_bounds = 0;
        }
        s->dim_stmt.typed = typed;
        s->dim_stmt.shared = shared;
        s->dim_stmt.as = typed_as;
        s->dim_stmt.as_missing = as_missing;
    }
    return s;
}

static stmt_t *parse_erase(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume ERASE */
    stmt_t *s = stmt_erase(line);
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
    }
    token_t t = lexer_next(&p->lex);
    canon_name(p, &t, 1);
    stmt_erase_add(s, t.text);
    while (lexer_match(&p->lex, TOK_COMMA)) {
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        t = lexer_next(&p->lex);
        canon_name(p, &t, 1);
        stmt_erase_add(s, t.text);
    }
    return s;
}

/* DATA: raw items, kept as the text they are (READ decides what they
 * mean, by its variable's type: GW-BASIC and QuickBASIC both) */
static stmt_t *parse_data(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume DATA; nothing is peeked after it */
    stmt_t *s = stmt_data(line);
    char item[256];
    int more, quoted;
    do {
        more = lexer_data_item(&p->lex, item, sizeof(item), &quoted);
        value_t v = val_string_cstr(item);
        int rc = stmt_data_add(s, v, quoted);
        val_clear(&v);
        if (rc < 0) {
            parser_error(p, ERR_OUT_OF_MEMORY); stmt_free(s); return NULL;
        }
    } while (more);
    return s;
}

static stmt_t *parse_read(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume READ */
    stmt_t *s = stmt_read(line);
    do {
        if (!parse_target(p, s, stmt_read_add_target)) { stmt_free(s); return NULL; }
    } while (lexer_match(&p->lex, TOK_COMMA));
    return s;
}

static stmt_t *parse_restore(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume RESTORE */
    char label[64] = "";
    if (lexer_check(&p->lex, TOK_IDENT)) {
        token_t t = lexer_next(&p->lex);
        strncpy(label, t.text, 63);
    } else if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
        token_t t = lexer_next(&p->lex);    /* RESTORE 150: a line number */
        int_label(label, t.ival);
    }
    return stmt_restore(label, line);
}

/* --- Stage 5: File I/O parsing --- */

/* Helper: parse #n file handle expression */
/* a file number, its # optional (QuickBASIC: CLOSE 1, OPEN ... AS 1) */
static expr_t *parse_file_handle(parser_t *p) {
    lexer_match(&p->lex, TOK_HASH);
    return parse_expr(p);
}

static int at_word(parser_t *p, const char *word) {
    return lexer_check(&p->lex, TOK_IDENT) && strcmp(lexer_peek(&p->lex)->text, word) == 0;
}

/* READ, WRITE or READ WRITE: what follows ACCESS and LOCK */
static int parse_read_write(parser_t *p) {
    int a = 0;
    if (lexer_match(&p->lex, TOK_READ)) a |= FACC_READ;
    if (lexer_match(&p->lex, TOK_WRITE)) a |= FACC_WRITE;
    if (!a) parser_error_detail(p, ERR_SYNTAX, "Expected READ or WRITE");
    return a;
}

/* OPEN file$ [FOR mode] [ACCESS READ|WRITE|READ WRITE]
 *      [SHARED|LOCK READ|WRITE|READ WRITE] AS [#]n [LEN = n]
 * OPEN mode$, [#]n, file$[, n] */
static stmt_t *parse_open(parser_t *p) {
    int line = lexer_peek(&p->lex)->line, mode = FMODE_RANDOM;
    expr_t *filename, *handle = NULL, *reclen = NULL, *how = NULL;
    stmt_t *s;
    lexer_skip(&p->lex); /* consume OPEN */
    filename = parse_expr(p);
    if (!filename) return NULL;
    if (lexer_match(&p->lex, TOK_COMMA)) {
        how = filename;
        filename = NULL;
        if (!(handle = parse_file_handle(p)) || !expect(p, TOK_COMMA) || !(filename = parse_expr(p)) ||
            (lexer_match(&p->lex, TOK_COMMA) && !(reclen = parse_expr(p)))) goto bad;
    } else {
        if (lexer_match(&p->lex, TOK_FOR)) {
            mode = lexer_match(&p->lex, TOK_INPUT) ? FMODE_INPUT : lexer_match(&p->lex, TOK_OUTPUT) ? FMODE_OUTPUT :
                   lexer_match(&p->lex, TOK_APPEND) ? FMODE_APPEND : lexer_match(&p->lex, TOK_BINARY) ? FMODE_BINARY :
                   lexer_match(&p->lex, TOK_RANDOM) ? FMODE_RANDOM : FMODE_NONE;
            if (mode == FMODE_NONE) {
                parser_error_detail(p, ERR_SYNTAX, "Expected INPUT, OUTPUT, APPEND, BINARY, or RANDOM");
                goto bad;
            }
        }
        if (at_word(p, "ACCESS")) { lexer_skip(&p->lex); mode |= parse_read_write(p); }
        if (at_word(p, "LOCK")) { lexer_skip(&p->lex); parse_read_write(p); }     /* (one program has the files) */
        else lexer_match(&p->lex, TOK_SHARED);
        if (p->error != ERR_NONE) goto bad;
        if (!lexer_match(&p->lex, TOK_AS)) {
            parser_error_detail(p, ERR_SYNTAX, "Expected AS #n in OPEN");
            goto bad;
        }
        if (!(handle = parse_file_handle(p))) goto bad;
        if (at_word(p, "LEN")) {
            lexer_skip(&p->lex);
            if (!expect(p, TOK_EQ) || !(reclen = parse_expr(p))) goto bad;
        }
    }
    s = stmt_open(filename, mode, handle, reclen, line);
    if (s) s->open_stmt.mode_expr = how;
    return s;
bad:
    expr_free(how); expr_free(filename); expr_free(handle); expr_free(reclen);
    return NULL;
}

/* FIELD [#]n, width AS v$, ...: the file, then each item, a statement apiece */
static stmt_t *parse_field(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    stmt_t *head = NULL, *tail = NULL, *s;
    expr_t *e;
    lexer_skip(&p->lex); /* consume FIELD */
    if (!(e = parse_file_handle(p)) || !(s = setting_of(p, "FIELD FILE", &e, 1, line))) return NULL;
    stmt_append(&head, &tail, s);
    do {
        expr_t *width, *t = NULL;
        if (!expect(p, TOK_COMMA) || !(width = parse_expr(p))) break;
        if (!expect(p, TOK_AS) || !(t = parse_primary(p)) || (t->type != EXPR_VARIABLE && t->type != EXPR_CALL)) {
            if (p->error == ERR_NONE) parser_error_detail(p, ERR_SYNTAX, "Expected a string variable");
            expr_free(t); expr_free(width);
            break;
        }
        s = stmt_alloc(STMT_FIELD, line);
        if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); break; }
        ast_name_copy(s->lrset.varname, t->type == EXPR_VARIABLE ? t->var.name : t->call.name);
        s->lrset.value = width;
        if (t->type == EXPR_VARIABLE) expr_free(t);
        else s->lrset.target = t;
        stmt_append(&head, &tail, s);
    } while (lexer_check(&p->lex, TOK_COMMA));
    if (p->error != ERR_NONE) { stmt_free(head); return NULL; }
    return head;
}

/* LOCK and UNLOCK [#]n[, record | [first] TO last] */
static stmt_t *parse_lock(parser_t *p, int line) {
    expr_t *e[3] = { parse_file_handle(p), NULL, NULL };
    if (e[0] && lexer_match(&p->lex, TOK_COMMA)) {
        if (!lexer_check(&p->lex, TOK_TO)) e[1] = parse_expr(p);
        if (p->error == ERR_NONE && lexer_match(&p->lex, TOK_TO)) e[2] = parse_expr(p);
    }
    if (p->error != ERR_NONE) { expr_free(e[0]); expr_free(e[1]); expr_free(e[2]); return NULL; }
    return setting_of(p, "LOCK", e, 3, line);
}

/* what follows a statement's file number: a comma, which QBasic requires */
static void file_comma(parser_t *p, const char *what) {
    if (!lexer_match(&p->lex, TOK_COMMA)) lexer_note(&p->lex, "expected-comma", "%s: no comma after its file number", what);
}

/* CLOSE [#n [, #n ...]] */
static stmt_t *parse_close(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume CLOSE */
    if (at_stmt_end(p))
        return stmt_close(NULL, line); /* close all */
    /* CLOSE #1, #2: one statement per file, chained */
    stmt_t *head = NULL, *tail = NULL;
    do {
        expr_t *handle = parse_file_handle(p);
        if (!handle) { stmt_free(head); return NULL; }
        stmt_t *s = stmt_close(handle, line);
        if (!s) { expr_free(handle); stmt_free(head); return NULL; }
        stmt_append(&head, &tail, s);
    } while (lexer_match(&p->lex, TOK_COMMA));
    return head;
}

/* PRINT #n, items... */
static stmt_t *parse_print_file(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    /* PRINT already consumed by caller, # already peeked */
    expr_t *handle = parse_file_handle(p);
    if (!handle) return NULL;
    file_comma(p, "PRINT #");
    stmt_t *s = stmt_print_file(handle, line);
    if (!parse_print_items(p, s, &s->print_file.using_expr, &s->print_file.using_at,
                           stmt_print_file_add)) { stmt_free(s); return NULL; }
    return s;
}

/* WRITE #n, items... */
static stmt_t *parse_write_stmt(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume WRITE */
    /* File variant: WRITE #n, expr, ... */
    if (lexer_check(&p->lex, TOK_HASH)) {
        expr_t *handle = parse_file_handle(p);
        if (!handle) return NULL;
        file_comma(p, "WRITE #");
        stmt_t *s = stmt_write_file(handle, line);
        while (!at_stmt_end(p)) {
            expr_t *e = parse_expr(p);
            if (!e || p->error != ERR_NONE) {
                expr_free(e); stmt_free(s); return NULL;
            }
            char sep = ',';
            if (!lexer_match(&p->lex, TOK_COMMA) && !lexer_match(&p->lex, TOK_SEMICOLON)) sep = '\0';
            if (stmt_write_file_add(s, e, sep) < 0) {
                parser_error(p, ERR_OUT_OF_MEMORY); stmt_free(s); return NULL;
            }
            if (sep == '\0') break;
            if (at_stmt_end(p)) { parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL; }
        }
        return s;
    }
    /* Console variant: WRITE expr, expr, ... */
    stmt_t *s = stmt_alloc(STMT_WRITE_CONSOLE, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->print.items = NULL;
    s->print.nitems = 0;
    s->print.using_expr = NULL;
    while (!at_stmt_end(p)) {
        expr_t *e = parse_expr(p);
        if (!e || p->error != ERR_NONE) {
            expr_free(e); stmt_free(s); return NULL;
        }
        char sep = ',';
        if (!lexer_match(&p->lex, TOK_COMMA) && !lexer_match(&p->lex, TOK_SEMICOLON)) sep = '\0';
        if (stmt_print_add(s, e, sep) < 0) {
            parser_error(p, ERR_OUT_OF_MEMORY); stmt_free(s); return NULL;
        }
        if (sep == '\0') break;
        if (at_stmt_end(p)) { parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL; }
    }
    return s;
}

/* INPUT #n, var, var$, ... */
static stmt_t *parse_input_file(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    /* INPUT already consumed by caller, # already peeked */
    expr_t *handle = parse_file_handle(p);
    if (!handle) return NULL;
    file_comma(p, "INPUT #");
    stmt_t *s = stmt_input_file(handle, line);
    do {        /* variables, or array elements */
        if (!parse_target(p, s, stmt_input_file_add_target)) { stmt_free(s); return NULL; }
    } while (lexer_match(&p->lex, TOK_COMMA));
    return s;
}

/* LINE INPUT [#n,] [prompt;] var$ */
static stmt_t *parse_line_input(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume LINE */
    if (!lexer_match(&p->lex, TOK_INPUT)) {
        /* Graphics form: LINE [[STEP](x1,y1)]-[STEP](x2,y2)... */
        if (lexer_check(&p->lex, TOK_LPAREN) ||
            lexer_check(&p->lex, TOK_MINUS) ||
            lexer_check(&p->lex, TOK_STEP)) {
            return parse_line_graphics(p, line);
        }
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    /* File variant: LINE INPUT #n, var$ */
    if (lexer_check(&p->lex, TOK_HASH)) {
        expr_t *handle = parse_file_handle(p);
        if (!handle) return NULL;
        file_comma(p, "LINE INPUT #");
        stmt_t *s = stmt_line_input(handle, line);
        if (!parse_target(p, s, stmt_input_file_add_target)) { stmt_free(s); return NULL; }
        return s;
    }
    /* Console variant: LINE INPUT [;] [prompt;] var$ */
    char *prompt = NULL;
    int same_line = lexer_match(&p->lex, TOK_SEMICOLON);
    if (lexer_check(&p->lex, TOK_STRING_LIT)) {
        token_t t = lexer_next(&p->lex);
        prompt = strdup(t.text);
        if (!prompt) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
        if (!lexer_match(&p->lex, TOK_SEMICOLON) && !expect(p, TOK_COMMA)) { free(prompt); return NULL; }
    }
    stmt_t *s = stmt_alloc(STMT_LINE_INPUT_CONSOLE, line);
    if (!s) { free(prompt); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->input.prompt = prompt;
    s->input.same_line = same_line;
    if (!parse_target(p, s, stmt_input_add_target)) { stmt_free(s); return NULL; }
    return s;
}

/* KILL file$ */
static stmt_t *parse_kill(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume KILL */
    expr_t *filename = parse_expr(p);
    if (!filename) return NULL;
    return stmt_kill(filename, line);
}

/* NAME old$ AS new$ */
static stmt_t *parse_name_stmt(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume NAME */
    expr_t *oldname = parse_expr(p);
    if (!oldname) return NULL;
    if (!lexer_match(&p->lex, TOK_AS)) {
        parser_error(p, ERR_SYNTAX); expr_free(oldname); return NULL;
    }
    expr_t *newname = parse_expr(p);
    if (!newname) { expr_free(oldname); return NULL; }
    return stmt_name(oldname, newname, line);
}

static int parse_gfx_coord(parser_t *p, expr_t **x, expr_t **y, int *step);

/* the array GET, PUT and PALETTE USING name, or its element; 0 for neither */
static int parse_gfx_array(parser_t *p, stmt_t *s) {
    expr_t *t;
    if (!lexer_check(&p->lex, TOK_IDENT)) { parser_error_detail(p, ERR_SYNTAX, "Expected an array"); return 0; }
    p->array_word = 1;
    if (!(t = parse_primary(p))) return 0;
    if (t->type == EXPR_VARIABLE) {     /* the array named alone: its first element */
        expr_t *c = expr_call(t->var.name, t->line);
        expr_free(t);
        if (!(t = c)) { parser_error(p, ERR_OUT_OF_MEMORY); return 0; }
    }
    s->gfx.target = t;
    if (t->type == EXPR_CALL) return 1;
    parser_error_detail(p, ERR_SYNTAX, "Expected an array");
    return 0;
}

/* GET [STEP](x1, y1)-[STEP](x2, y2), array[(subscripts)]
 * PUT [STEP](x, y), array[(subscripts)][, PSET|PRESET|AND|OR|XOR]
 * (GET or PUT consumed): the graphics forms, a screen's rectangle kept
 * in a numeric array as QuickBASIC lays it out */
static stmt_t *parse_gfx_get_put(parser_t *p, int is_put, int line) {
    stmt_t *s = stmt_alloc(is_put ? STMT_GFX_PUT : STMT_GFX_GET, line);
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    if (!parse_gfx_coord(p, &s->gfx.x1, &s->gfx.y1, &s->gfx.step1)) { stmt_free(s); return NULL; }
    if (!is_put) {
        if (!expect(p, TOK_MINUS) ||
            !parse_gfx_coord(p, &s->gfx.x2, &s->gfx.y2, &s->gfx.step2)) { stmt_free(s); return NULL; }
    }
    if (!expect(p, TOK_COMMA) || !parse_gfx_array(p, s)) { stmt_free(s); return NULL; }
    s->gfx.box = GFX_XOR;
    if (is_put && lexer_match(&p->lex, TOK_COMMA)) {
        token_type_t k = lexer_peek(&p->lex)->type;
        s->gfx.box = k == TOK_PSET ? GFX_PSET : k == TOK_PRESET ? GFX_PRESET : k == TOK_AND ? GFX_AND :
                     k == TOK_OR ? GFX_OR : k == TOK_XOR ? GFX_XOR : -1;
        if (s->gfx.box < 0) {
            parser_error_detail(p, ERR_SYNTAX, "Expected PSET, PRESET, AND, OR or XOR");
            stmt_free(s); return NULL;
        }
        lexer_skip(&p->lex);
    }
    return s;
}

/* GET #h[, [pos][, var]] / PUT #h[, [pos][, var]] -- or the graphics forms */
static stmt_t *parse_get_put(parser_t *p, int is_put) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume GET or PUT */
    if (lexer_check(&p->lex, TOK_LPAREN) || lexer_check(&p->lex, TOK_STEP))
        return parse_gfx_get_put(p, is_put, line);
    expr_t *handle = parse_file_handle(p);
    if (!handle) return NULL;
    /* [, [pos][, var]]: without the variable, a RANDOM file's record buffer */
    expr_t *position = NULL;
    if (lexer_match(&p->lex, TOK_COMMA) && !lexer_check(&p->lex, TOK_COMMA)) {
        position = parse_expr(p);
        if (!position) { expr_free(handle); return NULL; }
    }
    if (!lexer_match(&p->lex, TOK_COMMA))
        return is_put ? stmt_put(handle, position, "", VAL_INTEGER, line)
                      : stmt_get(handle, position, "", VAL_INTEGER, line);
    /* a variable, an array's element, or a field */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX);
        expr_free(handle); expr_free(position); return NULL;
    }
    expr_t *t = parse_primary(p);
    if (!t) { expr_free(handle); expr_free(position); return NULL; }
    const char *name = t->type == EXPR_VARIABLE ? t->var.name :
                       t->type == EXPR_FIELD_ACCESS ? t->field.var_name : t->call.name;
    val_type_t vt = var_type_from_name(name);
    stmt_t *s = is_put ? stmt_put(handle, position, name, vt, line)
                       : stmt_get(handle, position, name, vt, line);
    if (!s) { expr_free(t); return NULL; }
    if (t->type == EXPR_VARIABLE) expr_free(t);
    else s->get_put_stmt.target = t;
    return s;
}

/* SEEK #h, pos */
static stmt_t *parse_seek(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume SEEK */
    expr_t *handle = parse_file_handle(p);
    if (!handle) return NULL;
    if (!lexer_match(&p->lex, TOK_COMMA)) {
        parser_error(p, ERR_SYNTAX); expr_free(handle); return NULL;
    }
    expr_t *position = parse_expr(p);
    if (!position) { expr_free(handle); return NULL; }
    return stmt_seek(handle, position, line);
}

/* --- Stage 6: Line continuation support --- */

/* After scanning a token, check if the previous line ended with _
   We handle this in skip_eol: if the line before EOL ends with _,
   we treat it as line continuation and skip the EOL. */

/* --- Stage 6 parsing --- */

/* TYPE name ... END TYPE */
static stmt_t *parse_type_def(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    module_only(p, "TYPE");
    lexer_skip(&p->lex); /* consume TYPE */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    token_t name = lexer_next(&p->lex);
    stmt_t *s = stmt_type_def(name.text, line);
    if (strchr(name.text, '.') || name.suffix)
        lexer_note(&p->lex, "name", "TYPE %s, a name with a period or a type suffix", name.text);

    while (1) {
        while (lexer_check(&p->lex, TOK_EOL) || lexer_check(&p->lex, TOK_COLON)) lexer_skip(&p->lex);
        if (lexer_check(&p->lex, TOK_EOF)) {
            p->unended = 1;
            block_unended(p, line, "TYPE without END TYPE");
            stmt_free(s); return NULL;
        }
        if (check_end_keyword(p, TOK_TYPE)) {
            consume_end_keyword(p, TOK_TYPE);
            break;
        }
        /* field AS type */
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        token_t fname = lexer_next(&p->lex);
        if (!lexer_match(&p->lex, TOK_AS)) {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        token_t tname = lexer_next(&p->lex);
        val_type_t ft;
        if (!as_type(tname.text, &ft)) ft = VAL_RECORD;     /* (another TYPE's: a record in the record) */
        int fixlen = ft == VAL_STRING ? parse_fixlen(p) : 0;
        if (fixlen < 0) { stmt_free(s); return NULL; }
        int had = s->type_def.nfields;
        as_suffix_note(p, &fname);
        {
            char bare[64];
            field_t *f = realloc(p->fields, (size_t)(p->nfields + 1) * sizeof *f);
            bare_name(fname.text, bare);
            ast_name_copy(fname.text, bare);
            if (strchr(bare, '.')) lexer_note(&p->lex, "name", "the field %s with a period in its name", bare);
            for (int i = 0; i < s->type_def.nfields; i++)
                if (strcmp(s->type_def.fields[i].name, bare) == 0)
                    lexer_note(&p->lex, "dim-twice", "the field %s twice in its TYPE", bare);
            if (f) {
                p->fields = f;
                ast_name_copy(f[p->nfields].name, bare);
                f[p->nfields++].type = ft;
            }
        }
        stmt_type_def_add_field(s, fname.text, ft);
        if (s->type_def.nfields > had)
            s->type_def.fields[had].fixlen = fixlen;
        if (s->type_def.nfields > had && ft == VAL_RECORD)
            ast_name_copy(s->type_def.fields[had].rec, tname.text);
    }
    return s;
}

/* ON expr GOTO/GOSUB label1, label2, ... */
/* COMMON's names, in order, what CHAIN passes on: read ahead, nothing taken
 * (the statement's declarations are parsed after) */
static stmt_t *parse_common_list(parser_t *p, int line) {
    lexer_t at;
    stmt_t *s = stmt_alloc(STMT_COMMON, line);
    module_only(p, "COMMON");
    at = p->lex;
    int cap = 8;
    if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->common.names = malloc((size_t)cap * sizeof *s->common.names);
    s->common.is_array = malloc((size_t)cap);
    while (s->common.names && s->common.is_array &&
           (lexer_check(&p->lex, TOK_IDENT) || lexer_check(&p->lex, TOK_NAME))) {
        token_t t = lexer_next(&p->lex);
        if (s->common.n == cap) {
            cap *= 2;
            s->common.names = realloc(s->common.names, (size_t)cap * sizeof *s->common.names);
            s->common.is_array = realloc(s->common.is_array, (size_t)cap);
            if (!s->common.names || !s->common.is_array) break;
        }
        snprintf(s->common.names[s->common.n], sizeof s->common.names[0], "%.62s%s", t.text, t.suffix == '!' ? "!" : "");
        s->common.is_array[s->common.n] = 0;
        if (lexer_match(&p->lex, TOK_LPAREN)) {
            s->common.is_array[s->common.n] = 1;
            while (!at_stmt_end(p) && !lexer_check(&p->lex, TOK_RPAREN)) lexer_skip(&p->lex);
            lexer_match(&p->lex, TOK_RPAREN);
        }
        s->common.n++;
        if (lexer_check(&p->lex, TOK_AS))
            while (!at_stmt_end(p) && !lexer_check(&p->lex, TOK_COMMA)) lexer_skip(&p->lex);
        if (!lexer_match(&p->lex, TOK_COMMA)) break;
    }
    lexer_back(&p->lex, &at);
    s->common.as = calloc((size_t)(s->common.n ? s->common.n : 1), sizeof *s->common.as);
    if (!s->common.names || !s->common.is_array || !s->common.as) {
        stmt_free(s);
        parser_error(p, ERR_OUT_OF_MEMORY);
        return NULL;
    }
    for (int i = 0; i < s->common.n; i++) s->common.as[i].type = -1;
    return s;
}

/* the list's names as the tree has them, its declarations read */
static void common_names(parser_t *p, stmt_t *s) {
    for (int i = 0; i < s->common.n; i++) {
        char *name = s->common.names[i];
        int array = s->common.is_array[i];
        size_t n = strlen(name);
        token_t t;
        memset(&t, 0, sizeof t);
        if (n && strchr("%&!#$", name[n - 1])) t.suffix = name[n - 1];
        if (t.suffix == '!') name[n - 1] = '\0';
        ast_name_copy(t.text, name);
        canon_name(p, &t, array);
        ast_name_copy(name, t.text);
        if (array) {
            char (*t2)[64] = realloc(p->common_arrays, (size_t)(p->ncommon_arrays + 1) * sizeof *t2);
            if (t2) {
                p->common_arrays = t2;
                ast_name_copy(p->common_arrays[p->ncommon_arrays++], name);
            }
        }
    }
}

/* the event the current token names, or -1: TIMER, PEN and STRIG are only
 * names otherwise */
static int event_kind(parser_t *p) {
    token_t *t = lexer_peek(&p->lex);
    if (t->type == TOK_KEY) return EV_KEY;
    if (t->type == TOK_PLAY) return EV_PLAY;
    if (t->type != TOK_IDENT) return -1;
    if (strcmp(t->text, "TIMER") == 0) return EV_TIMER;
    if (strcmp(t->text, "STRIG") == 0) return EV_STRIG;
    if (strcmp(t->text, "PEN") == 0) return EV_PEN;
    return -1;
}

/* ON, OFF or STOP next (taken), or -1 (nothing taken) */
static int event_action(parser_t *p) {
    token_t *t = lexer_peek(&p->lex);
    if (t->type == TOK_ON) { lexer_skip(&p->lex); return EV_ON; }
    if (t->type == TOK_IDENT && strcmp(t->text, "OFF") == 0) { lexer_skip(&p->lex); return EV_OFF; }
    if (t->type == TOK_IDENT && strcmp(t->text, "STOP") == 0) { lexer_skip(&p->lex); return EV_STOP; }
    return -1;
}

/* TIMER ON, KEY(n) OFF, PLAY STOP ...: the statement, or NULL with nothing
 * taken when these are not that (a variable PEN, an array STRIG, PLAY's
 * string) */
static stmt_t *parse_event_set(parser_t *p) {
    int kind = event_kind(p), action, line = lexer_peek(&p->lex)->line;
    lexer_t at = p->lex;
    expr_t *n = NULL;
    stmt_t *s;
    if (kind < 0) return NULL;
    lexer_skip(&p->lex);
    if (lexer_check(&p->lex, TOK_LPAREN) && (kind == EV_KEY || kind == EV_STRIG)) {
        lexer_skip(&p->lex);
        n = parse_expr(p);
        if (!n || !lexer_match(&p->lex, TOK_RPAREN)) {
            if (n) expr_free(n);
            p->lex = at;
            p->error = ERR_NONE;
            return NULL;
        }
    }
    action = event_action(p);
    if (action < 0 || (kind == EV_KEY && !n)) {
        if (n) expr_free(n);
        p->lex = at;
        return NULL;
    }
    if (!(s = stmt_alloc(STMT_EVENT_SET, line))) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    s->event.kind = kind;
    s->event.n = n;
    s->event.action = action;
    return s;
}

/* ON ERROR GOTO label / ON ERROR GOTO 0 */
static stmt_t *parse_on(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume ON */

    /* ON ERROR GOTO label */
    if (lexer_check(&p->lex, TOK_ERROR)) {
        lexer_skip(&p->lex);
        if (!lexer_match(&p->lex, TOK_GOTO)) {
            parser_error(p, ERR_SYNTAX); return NULL;
        }
        /* ON ERROR GOTO 0 = disable error handling */
        if (lexer_check(&p->lex, TOK_INTEGER_LIT) &&
            lexer_peek(&p->lex)->ival == 0) {
            lexer_skip(&p->lex);
            return stmt_on_error("", line);
        }
        char err_label[64];
        if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
            token_t num = lexer_next(&p->lex);
            int_label(err_label, num.ival);
        } else if (lexer_check(&p->lex, TOK_IDENT)) {
            token_t label = lexer_next(&p->lex);
            strncpy(err_label, label.text, 63);
            err_label[63] = '\0';
        } else {
            parser_error(p, ERR_SYNTAX); return NULL;
        }
        return stmt_on_error(err_label, line);
    }

    /* ON TIMER(n) GOSUB label, and KEY(n), PLAY(n), STRIG(n), PEN */
    {
        int kind = event_kind(p);
        if (kind >= 0) {
            stmt_t *ev = stmt_alloc(STMT_EVENT_ON, line);
            if (!ev) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            ev->event.kind = kind;
            lexer_skip(&p->lex);
            if (kind != EV_PEN) {
                if (!expect(p, TOK_LPAREN)) { stmt_free(ev); return NULL; }
                ev->event.n = parse_expr(p);
                if (!ev->event.n || !expect(p, TOK_RPAREN)) { stmt_free(ev); return NULL; }
            }
            if (!expect(p, TOK_GOSUB)) { stmt_free(ev); return NULL; }
            if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
                token_t num = lexer_next(&p->lex);
                if (num.ival != 0) int_label(ev->event.label, num.ival);    /* (0: no handler) */
            } else if (lexer_check(&p->lex, TOK_IDENT)) {
                token_t lab = lexer_next(&p->lex);
                ast_name_copy(ev->event.label, lab.text);
            } else {
                parser_error(p, ERR_SYNTAX);
                stmt_free(ev);
                return NULL;
            }
            return ev;
        }
    }

    /* ON expr GOTO/GOSUB label1, label2, ... */
    expr_t *index = parse_expr(p);
    if (!index) return NULL;

    int is_gosub = 0;
    if (lexer_check(&p->lex, TOK_GOTO)) {
        lexer_skip(&p->lex);
    } else if (lexer_check(&p->lex, TOK_GOSUB)) {
        lexer_skip(&p->lex);
        is_gosub = 1;
    } else {
        parser_error(p, ERR_SYNTAX); expr_free(index); return NULL;
    }

    stmt_t *s = is_gosub ? stmt_on_gosub(index, line) : stmt_on_goto(index, line);

    {
        char lbl[64];
        if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
            token_t num = lexer_next(&p->lex);
            int_label(lbl, num.ival);
        } else if (lexer_check(&p->lex, TOK_IDENT)) {
            token_t label = lexer_next(&p->lex);
            strncpy(lbl, label.text, 63); lbl[63] = '\0';
        } else {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        stmt_on_branch_add_label(s, lbl);
    }
    while (lexer_match(&p->lex, TOK_COMMA)) {
        char lbl[64];
        if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
            token_t num = lexer_next(&p->lex);
            int_label(lbl, num.ival);
        } else if (lexer_check(&p->lex, TOK_IDENT)) {
            token_t label = lexer_next(&p->lex);
            strncpy(lbl, label.text, 63); lbl[63] = '\0';
        } else {
            parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
        }
        stmt_on_branch_add_label(s, lbl);
    }
    return s;
}

/* RESUME [NEXT | label | linenumber] */
static stmt_t *parse_resume(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume RESUME */
    if (p->in_proc || p->in_def_fn) {
        parser_error_detail(p, ERR_SYNTAX, "RESUME in a SUB, FUNCTION or DEF FN");
        return NULL;
    }
    if (lexer_check(&p->lex, TOK_NEXT)) {
        lexer_skip(&p->lex);
        return stmt_resume(1, NULL, line);
    }
    /* RESUME linenumber */
    if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
        token_t num = lexer_next(&p->lex);
        char label[64];
        if (num.ival == 0) return stmt_resume(0, NULL, line);   /* (RESUME 0 is RESUME) */
        int_label(label, num.ival);
        return stmt_resume(2, label, line);
    }
    /* RESUME label */
    if (lexer_check(&p->lex, TOK_IDENT)) {
        token_t lbl = lexer_next(&p->lex);
        return stmt_resume(2, lbl.text, line);
    }
    /* Bare RESUME */
    return stmt_resume(0, NULL, line);
}

/* ERROR n */
static stmt_t *parse_error_stmt(parser_t *p) {
    int line = lexer_peek(&p->lex)->line;
    lexer_skip(&p->lex); /* consume ERROR */
    expr_t *errnum = parse_expr(p);
    if (!errnum) return NULL;
    return stmt_error_raise(errnum, line);
}

/* DEFINT/DEFDBL/DEFSTR A-Z */
/* DEFINT A-C, X ...: one statement per range, chained */
static stmt_t *parse_deftype(parser_t *p, val_type_t type) {
    int line = lexer_peek(&p->lex)->line;
    stmt_t *head = NULL, *tail = NULL;
    lexer_skip(&p->lex); /* consume DEFINT/DEFDBL/DEFSTR */
    do {
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); stmt_free(head); return NULL;
        }
        token_t from_tok = lexer_next(&p->lex);
        char from = from_tok.text[0];
        char to = from;
        if (lexer_match(&p->lex, TOK_MINUS)) {
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); stmt_free(head); return NULL;
            }
            token_t to_tok = lexer_next(&p->lex);
            to = to_tok.text[0];
            if (to < from) { char c = to; to = from; from = c; }    /* (Z-A is A-Z) */
        }
        stmt_t *s = stmt_deftype(type, from, to, line);
        if (!s) { stmt_free(head); return NULL; }
        for (int c = from; c <= to; c++)        /* (the text from here on) */
            if (c >= 'A' && c <= 'Z') p->deftype[c - 'A'] = type;
        stmt_append(&head, &tail, s);
    } while (lexer_match(&p->lex, TOK_COMMA));
    return head;
}

/* Handle ident(...) which could be array assignment or call */
static stmt_t *parse_paren_dispatch(parser_t *p, const char *name, const char *aname, int line) {
    lexer_skip(&p->lex); /* consume ( */

    expr_t *args[16];
    int nargs = 0;

    if (!lexer_check(&p->lex, TOK_RPAREN)) {
        args[0] = parse_expr(p);
        if (!args[0]) return NULL;
        nargs = 1;
        while (lexer_match(&p->lex, TOK_COMMA)) {
            if (nargs >= 16) {
                parser_error(p, ERR_SYNTAX);
                for (int i = 0; i < nargs; i++) expr_free(args[i]);
                return NULL;
            }
            args[nargs] = parse_expr(p);
            if (!args[nargs]) {
                for (int i = 0; i < nargs; i++) expr_free(args[i]);
                return NULL;
            }
            nargs++;
        }
    }

    if (!expect(p, TOK_RPAREN)) {
        for (int i = 0; i < nargs; i++) expr_free(args[i]);
        return NULL;
    }

    /* an element's field: name(subscripts).field = expr */
    if (lexer_check(&p->lex, TOK_DOT)) {
        lexer_skip(&p->lex);
        expr_t *elem = expr_call(aname, line);
        if (!elem || nargs > 8 || !lexer_check(&p->lex, TOK_IDENT)) {
            for (int i = 0; i < nargs; i++) expr_free(args[i]);
            expr_free(elem);
            parser_error(p, ERR_SYNTAX);
            return NULL;
        }
        for (int i = 0; i < nargs; i++) expr_call_add_arg(elem, args[i]);
        token_t field = field_token(p);
        expr_t *val = NULL;
        if (!expect(p, TOK_EQ) || !(val = parse_expr(p))) { expr_free(elem); return NULL; }
        return field_assignment(field_path(aname, elem, field.text, line), val, line);
    }

    /* MID$ l-value assignment: MID$(var$, start [, length]) = expr */
    if (strcmp(name, "MID$") == 0 && lexer_check(&p->lex, TOK_EQ)) {
        /* (the string a variable, an array's element, or a field) */
        expr_t *a0 = nargs ? args[0] : NULL;
        if (nargs < 2 || nargs > 3 || (a0->type != EXPR_VARIABLE && a0->type != EXPR_FIELD_ACCESS &&
                                       !(a0->type == EXPR_CALL && a0->call.nargs > 0))) {
            parser_error(p, ERR_SYNTAX);
            for (int i = 0; i < nargs; i++) expr_free(args[i]);
            return NULL;
        }
        lexer_skip(&p->lex); /* consume = */
        const char *vn = a0->type == EXPR_VARIABLE ? a0->var.name :
                         a0->type == EXPR_FIELD_ACCESS ? a0->field.var_name : a0->call.name;
        char var_name[64];
        strncpy(var_name, vn, 63);
        var_name[63] = '\0';
        expr_t *start = args[1];
        expr_t *length = (nargs == 3) ? args[2] : NULL;
        expr_t *target = a0->type == EXPR_VARIABLE ? NULL : a0;
        if (!target) expr_free(a0); /* free the variable expr node */
        expr_t *value = parse_expr(p);
        if (!value) {
            expr_free(start); expr_free(length); expr_free(target);
            return NULL;
        }
        stmt_t *ms = stmt_mid_assign(var_name, start, length, value, line);
        if (ms) ms->mid_assign.target = target;
        else expr_free(target);
        return ms;
    }

    /* Array assignment: ident(indices) = expr */
    if (lexer_check(&p->lex, TOK_EQ)) {
        lexer_skip(&p->lex);
        expr_t *value = parse_expr(p);
        if (!value) {
            for (int i = 0; i < nargs; i++) expr_free(args[i]);
            return NULL;
        }
        return stmt_array_assign(aname, var_type_from_name(aname),
                                 args, nargs, value, line);
    }

    /* Otherwise it's a call with parens: name (x), no CALL -- x in
     * parentheses, QBasic's way of passing it by value (a() stays an array);
     * more may follow, name (x), (y).  name(x, y) is ours alone */
    stmt_t *s = stmt_call(name, line);
    if (nargs == 1 && !(args[0]->type == EXPR_CALL && args[0]->call.nargs == 0))
        args[0]->paren = 1;
    if (nargs > 1) lexer_note(&p->lex, "expected-equals", "%s(...) with several arguments and no CALL", name);
    for (int i = 0; i < nargs; i++)
        stmt_call_add_arg(s, args[i]);
    while (nargs == 1 && lexer_match(&p->lex, TOK_COMMA)) {
        expr_t *arg = parse_expr(p);
        if (!arg) { stmt_free(s); return NULL; }
        if (!room_for(p, s->call_stmt.nargs)) { expr_free(arg); stmt_free(s); return NULL; }
        stmt_call_add_arg(s, arg);
    }
    return s;
}

/* What follows an assignment's target name, with or without LET:
 * = expr, .field = expr, or (subscripts) = expr -- the last parsed by
 * parse_paren_dispatch, so name(args) with no = comes back as a call.
 * NULL, with no error set, when none of the three follows. */
/* a setting's call of n arguments, an empty string for one left out */
static stmt_t *setting_of(parser_t *p, const char *what, expr_t **e, int n, int line) {
    stmt_t *s = stmt_call(what, line);
    int ok = s != NULL;
    for (int i = 0; i < n; i++) {
        if (ok && !e[i] && !(e[i] = expr_literal(val_string_cstr(""), line))) ok = 0;
        if (ok) stmt_call_add_arg(s, e[i]);
        else expr_free(e[i]);
    }
    if (!ok) { stmt_free(s); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
    return s;
}

/* a string, by how it is written */
static int expr_is_text(const expr_t *e) {
    if (e->type == EXPR_LITERAL) return e->literal.type == VAL_STRING;
    if (e->type == EXPR_VARIABLE) return e->var.var_type == VAL_STRING;
    if (e->type == EXPR_CALL) return e->call.name[strlen(e->call.name) - 1] == '$';
    if (e->type == EXPR_BINARY) return expr_is_text(e->binary.left);
    return 0;
}

/* up to max arguments, any but the last left out: how many places, or -1 */
static int parse_optional(parser_t *p, expr_t **e, int max) {
    int n = 0;
    for (int i = 0; i < max; i++) e[i] = NULL;
    if (at_stmt_end(p)) return 0;
    for (;;) {
        if (n == max) parser_error(p, ERR_SYNTAX);
        else if (!lexer_check(&p->lex, TOK_COMMA)) e[n] = parse_expr(p);
        if (p->error == ERR_NONE && n < max) {
            n++;
            if (lexer_match(&p->lex, TOK_COMMA)) continue;
            if (!e[n - 1] || !at_stmt_end(p)) parser_error(p, ERR_SYNTAX);
        }
        break;
    }
    if (p->error == ERR_NONE) return n;
    for (int i = 0; i < max; i++) { expr_free(e[i]); e[i] = NULL; }
    return -1;
}

/* DATE$ = e, TIME$ = e, ENVIRON e: a call of what sets it */
static stmt_t *parse_setting(parser_t *p, const char *what, int line) {
    expr_t *e = parse_expr(p);
    stmt_t *s;
    if (!e) return NULL;
    if (!(s = stmt_call(what, line))) { expr_free(e); return NULL; }
    stmt_call_add_arg(s, e);
    return s;
}

static stmt_t *parse_assignment(parser_t *p, token_t *var) {
    char rec[64], field[64];
    if (strcmp(var->text, "ERR") == 0 || strcmp(var->text, "ERL") == 0 || strncmp(var->text, "ERDEV", 5) == 0)
        if (word_reserved(var->text)) {
            parser_error_detail(p, ERR_SYNTAX, "ERR, ERL and ERDEV cannot be given a value");
            return NULL;
        }
    if (lexer_check(&p->lex, TOK_EQ) && record_split(p, var, rec, field)) {
        lexer_skip(&p->lex);
        expr_t *val = parse_expr(p);
        if (!val) return NULL;
        return field_assignment(field_path(rec, NULL, field, var->line), val, var->line);
    }
    if (lexer_check(&p->lex, TOK_EQ) && ast_setting(var->text)) {
        lexer_skip(&p->lex);
        return parse_setting(p, var->text, var->line);
    }
    if (lexer_check(&p->lex, TOK_EQ)) {
        token_t c = *var;
        canon_tok(p, &c);
        return parse_assign(p, c.text);
    }
    if (lexer_check(&p->lex, TOK_DOT)) {
        lexer_skip(&p->lex); /* consume . */
        if (!lexer_check(&p->lex, TOK_IDENT)) {
            parser_error(p, ERR_SYNTAX); return NULL;
        }
        token_t field = field_token(p);
        if (!expect(p, TOK_EQ)) return NULL;
        expr_t *val = parse_expr(p);
        if (!val) return NULL;
        return field_assignment(field_path(var->text, NULL, field.text, var->line), val, var->line);
    }
    if (lexer_check(&p->lex, TOK_LPAREN))
    {
        token_t c = *var;               /* (an array assigned is the DEFtype's; a SUB called is not) */
        canon_tok(p, &c);
        return parse_paren_dispatch(p, var->text, c.text, var->line);
    }
    return NULL;
}

static stmt_t *parse_option(parser_t *p, int line) {
    /* Already consumed "OPTION" as an ident. Expect BASE 0/1 or EXPLICIT */
    if (!lexer_check(&p->lex, TOK_IDENT)) {
        parser_error(p, ERR_SYNTAX); return NULL;
    }
    if (strcmp(lexer_peek(&p->lex)->text, "BASE") == 0) {
        lexer_skip(&p->lex); /* consume BASE */
        if (!lexer_check(&p->lex, TOK_INTEGER_LIT)) {
            parser_error(p, ERR_SYNTAX); return NULL;
        }
        token_t t = lexer_next(&p->lex);
        if (t.ival != 0 && t.ival != 1) {
            parser_error(p, ERR_ILLEGAL_FUNCTION_CALL); return NULL;
        }
        return stmt_option_base(t.ival, line);
    }
    if (strcmp(lexer_peek(&p->lex)->text, "EXPLICIT") == 0) {
        lexer_skip(&p->lex);
        p->explicit_names = 1;
        return stmt_alloc(STMT_OPTION_EXPLICIT, line);
    }
    parser_error(p, ERR_SYNTAX);
    return NULL;
}

/* --- Main statement dispatch --- */

static stmt_t *parse_stmt_in(parser_t *p);

/* a statement; noted when it follows another on its line with no colon,
 * THEN or ELSE between (and not after the line's number) */
static stmt_t *parse_stmt(parser_t *p) {
    token_t *tok;
    int unsep;
    stmt_t *s;
    if (p->error != ERR_NONE) return NULL;
    tok = lexer_peek(&p->lex);
    /* (IF c GOTO n is one; DATA's items are text, its rest the parser's) */
    unsep = !tok->first && (int)p->lex.prev != -1 && p->lex.prev != TOK_COLON && p->lex.prev != TOK_EOL &&
            p->lex.prev != TOK_THEN && p->lex.prev != TOK_ELSE && tok->type != TOK_GOTO &&
            p->lex.prev != TOK_DATA &&
            !(p->lex.prev_first && (p->lex.prev == TOK_INTEGER_LIT || p->lex.prev == TOK_DOUBLE_LIT));
    s = parse_stmt_in(p);
    if (s && unsep) s->unsep = 1;
    return s;
}

static stmt_t *parse_stmt_in(parser_t *p) {
    if (p->error != ERR_NONE) return NULL;
    token_t *tok = lexer_peek(&p->lex);

    /* 1.1 first on its line: a label (QuickBASIC's line numbers may have dots) */
    if (tok->type == TOK_DOUBLE_LIT && tok->first && strchr(tok->text, '.') &&
        !strpbrk(tok->text, "EeDd")) {
        int line = tok->line;
        stmt_t *ls = stmt_label(tok->text, line);
        lexer_skip(&p->lex);
        return ls;
    }
    /* Line number at start of statement → label only (body parsed by caller) */
    if (tok->type == TOK_INTEGER_LIT && !tok->first) {
        parser_error_detail(p, ERR_UNEXPECTED_TOKEN, "Unexpected integer");
        return NULL;
    }
    if (tok->type == TOK_INTEGER_LIT) {
        char label_name[64];
        int_label(label_name, tok->ival);
        int line = tok->line;
        lexer_skip(&p->lex);
        return stmt_label(label_name, line);
    }

    if (tok->type == TOK_IDENT) {         /* TIMER ON, STRIG(0) OFF, PEN STOP */
        stmt_t *ev = parse_event_set(p);
        if (ev) return ev;
    }
    switch (tok->type) {
        case TOK_PRINT:    return parse_print(p);
        case TOK_NEXT:     return parse_next(p);
        case TOK_LPRINT: {
            /* LPRINT: like PRINT but to stderr. Reuse parse_print, change type. */
            stmt_t *s = parse_print(p);
            if (s) s->type = STMT_LPRINT;
            return s;
        }
        case TOK_INPUT:    return parse_input(p);
        case TOK_CLS:      return parse_cls(p);
        case TOK_LOCATE:   return parse_locate(p);
        case TOK_COLOR:    return parse_color(p);
        case TOK_IF:       return parse_if(p);
        case TOK_FOR:      return parse_for(p);
        case TOK_WHILE:    return parse_while(p);
        case TOK_DO:       return parse_do(p);
        case TOK_SELECT:   return parse_select(p);
        case TOK_EXIT:     return parse_exit(p);
        case TOK_CONST:    return parse_const(p);
        case TOK_SHARED:   return parse_shared(p);
        case TOK_STATIC: {
            int line = tok->line;
            lexer_skip(&p->lex); /* consume STATIC */
            stmt_t *s = stmt_static_decl(line);
            if (p->scope < 0 && !p->in_def_fn)
                lexer_note(&p->lex, "not-in-main", "%s outside a SUB or FUNCTION", "STATIC");
            do {
                if (!lexer_check(&p->lex, TOK_IDENT)) {
                    parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
                }
                if (!list_name(p, s, 0)) { stmt_free(s); return NULL; }
            } while (lexer_match(&p->lex, TOK_COMMA));
            return s;
        }
        case TOK_SUB:      return parse_sub(p);
        case TOK_FUNCTION: return parse_function(p);
        case TOK_CALL:     return parse_call(p);
        case TOK_DECLARE:  return parse_declare(p);
        case TOK_DIM:      return parse_dim_or_redim(p, 0);
        case TOK_REDIM:    return parse_dim_or_redim(p, 1);
        case TOK_ERASE:    return parse_erase(p);
        case TOK_DATA:     return parse_data(p);
        case TOK_READ:     return parse_read(p);
        case TOK_RESTORE:  return parse_restore(p);

        case TOK_SWAP: {
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *lhs = parse_primary(p);
            if (!lhs) return NULL;
            if (!lexer_match(&p->lex, TOK_COMMA)) {
                expr_free(lhs);
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            expr_t *rhs = parse_primary(p);
            if (!rhs) { expr_free(lhs); return NULL; }
            return stmt_swap(lhs, rhs, line);
        }

        case TOK_RANDOMIZE: {
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *seed = NULL;
            if (!at_stmt_end(p))
                seed = parse_expr(p);
            return stmt_randomize(seed, line);
        }

        case TOK_SLEEP: {
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *dur = NULL;
            if (!at_stmt_end(p))
                dur = parse_expr(p);
            return stmt_sleep(dur, line);
        }

        case TOK_OPEN:     return parse_open(p);
        case TOK_CLOSE:    return parse_close(p);
        case TOK_WRITE:    return parse_write_stmt(p);
        case TOK_LINE:     return parse_line_input(p);
        case TOK_KILL:     return parse_kill(p);
        case TOK_NAME:     return parse_name_stmt(p);
        case TOK_GET:      return parse_get_put(p, 0);
        case TOK_PUT:      return parse_get_put(p, 1);
        case TOK_SEEK:     return parse_seek(p);

        case TOK_TYPE:     return parse_type_def(p);
        case TOK_ON:       return parse_on(p);
        case TOK_RESUME:   return parse_resume(p);
        case TOK_ERROR:    return parse_error_stmt(p);
        case TOK_DEFINT:   return parse_deftype(p, VAL_INTEGER);
        case TOK_DEFLNG:   return parse_deftype(p, VAL_LONG);
        case TOK_DEFDBL:   return parse_deftype(p, VAL_DOUBLE);
        case TOK_DEFSNG:   return parse_deftype(p, VAL_SINGLE);
        case TOK_DEFSTR:   return parse_deftype(p, VAL_STRING);

        case TOK_BEEP:
            lexer_skip(&p->lex);
            return stmt_alloc(STMT_BEEP, tok->line);

        case TOK_TRACE: {
            int line = tok->line;
            lexer_skip(&p->lex);
            stmt_t *s = stmt_alloc(STMT_TRACE, line);
            if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            /* Expect ON (keyword) or OFF (identifier) */
            if (lexer_check(&p->lex, TOK_ON)) {
                lexer_skip(&p->lex);
                s->trace.enabled = 1;
            } else if (lexer_check(&p->lex, TOK_IDENT)) {
                token_t t = lexer_next(&p->lex);
                if (strcmp(t.text, "OFF") == 0)
                    s->trace.enabled = 0;
                else {
                    parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
                }
            } else {
                parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
            }
            return s;
        }

        case TOK_SPLIT: {
            /* SPLIT str_expr, delim_expr, arrayname$() */
            int line = tok->line;
            lexer_skip(&p->lex);
            stmt_t *s = stmt_alloc(STMT_SPLIT, line);
            if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->split.str_expr = parse_expr(p);
            if (!s->split.str_expr || p->error != ERR_NONE) {
                stmt_free(s); return NULL;
            }
            if (!lexer_match(&p->lex, TOK_COMMA)) {
                parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
            }
            s->split.delim_expr = parse_expr(p);
            if (!s->split.delim_expr || p->error != ERR_NONE) {
                stmt_free(s); return NULL;
            }
            if (!lexer_match(&p->lex, TOK_COMMA)) {
                parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
            }
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); stmt_free(s); return NULL;
            }
            token_t arr = lexer_next(&p->lex);
            canon_name(p, &arr, 1);
            strncpy(s->split.array_name, arr.text, 63);
            s->split.array_name[63] = '\0';
            /* Optional () after array name */
            if (lexer_match(&p->lex, TOK_LPAREN))
                lexer_match(&p->lex, TOK_RPAREN);
            return s;
        }

        case TOK_DEF: {
            int line = tok->line;
            lexer_skip(&p->lex);
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error_detail(p, ERR_SYNTAX, "Expected FN name or SEG after DEF");
                return NULL;
            }
            /* DEF SEG [= expr] */
            if (strcmp(lexer_peek(&p->lex)->text, "SEG") == 0) {
                lexer_skip(&p->lex); /* consume SEG */
                stmt_t *s = stmt_alloc(STMT_DEF_SEG, line);
                if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
                s->shell_stmt.command = NULL;
                if (lexer_match(&p->lex, TOK_EQ)) {
                    s->shell_stmt.command = parse_expr(p);
                    if (!s->shell_stmt.command) { stmt_free(s); return NULL; }
                }
                return s;
            }
            return parse_def_fn(p, line);
        }

        case TOK_SHELL: {
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *cmd = NULL;
            if (!at_stmt_end(p) && !(cmd = parse_expr(p))) return NULL;
            stmt_t *s = stmt_alloc(STMT_SHELL, line);
            if (!s) { expr_free(cmd); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->shell_stmt.command = cmd;
            return s;
        }

        case TOK_CHDIR: case TOK_MKDIR: case TOK_RMDIR: {
            stmt_type_t stype = (tok->type == TOK_CHDIR) ? STMT_CHDIR :
                                (tok->type == TOK_MKDIR) ? STMT_MKDIR : STMT_RMDIR;
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *path = parse_expr(p);
            if (!path) return NULL;
            stmt_t *s = stmt_alloc(stype, line);
            if (!s) { expr_free(path); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->shell_stmt.command = path;
            return s;
        }

        case TOK_POKE: {
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *addr = parse_expr(p);
            if (!addr) return NULL;
            if (!lexer_match(&p->lex, TOK_COMMA)) {
                expr_free(addr);
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            expr_t *val = parse_expr(p);
            if (!val) { expr_free(addr); return NULL; }
            stmt_t *s = stmt_alloc(STMT_POKE, line);
            if (!s) { expr_free(addr); expr_free(val); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->poke_stmt.addr = addr;
            s->poke_stmt.value = val;
            return s;
        }

        case TOK_SCREEN: {
            int line = tok->line;
            lexer_skip(&p->lex);
            /* SCREEN [mode][, [burst][, [the page printed to][, the one shown]]] */
            expr_t *e[4];
            int n = parse_optional(p, e, 4);
            if (n < 0) return NULL;
            if (n == 0) e[0] = expr_literal(val_integer(-1), line);     /* (an error, run) */
            if (n > 1) return setting_of(p, "SCREEN PAGES", e, 4, line);
            stmt_t *s = stmt_alloc(STMT_SCREEN, line);
            if (!s) { expr_free(e[0]); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->shell_stmt.command = e[0];
            return s;
        }

        case TOK_PSET:   return parse_pset(p, 0);
        case TOK_PRESET: return parse_pset(p, 1);
        case TOK_CIRCLE: return parse_circle(p);
        case TOK_PAINT:  return parse_paint(p);
        case TOK_DRAW: {                /* DRAW s$: the drawing language's string */
            int line = tok->line;
            lexer_skip(&p->lex);
            expr_t *e = parse_expr(p);
            if (!e) return NULL;
            stmt_t *s = stmt_alloc(STMT_DRAW, line);
            if (!s) { expr_free(e); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->shell_stmt.command = e;
            return s;
        }

        case TOK_LSET: case TOK_RSET: {
            stmt_type_t stype = (tok->type == TOK_LSET) ? STMT_LSET : STMT_RSET;
            int line = tok->line;
            lexer_skip(&p->lex);
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            /* a variable, an array's element, or a field */
            expr_t *t = parse_primary(p), *val;
            if (!t) return NULL;
            if (t->type != EXPR_VARIABLE && t->type != EXPR_CALL && t->type != EXPR_FIELD_ACCESS) {
                parser_error(p, ERR_SYNTAX); expr_free(t); return NULL;
            }
            if (!expect(p, TOK_EQ) || !(val = parse_expr(p))) { expr_free(t); return NULL; }
            stmt_t *s = stmt_alloc(stype, line);
            if (!s) { expr_free(t); expr_free(val); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            ast_name_copy(s->lrset.varname, t->type == EXPR_VARIABLE ? t->var.name :
                                            t->type == EXPR_CALL ? t->call.name : t->field.var_name);
            s->lrset.value = val;
            if (t->type == EXPR_VARIABLE) expr_free(t);
            else s->lrset.target = t;
            return s;
        }

        case TOK_WIDTH: {
            int line = tok->line;
            lexer_skip(&p->lex);
            /* WIDTH cols[, rows], or WIDTH , rows: the columns kept; WIDTH
             * LPRINT n; WIDTH device$, n */
            expr_t *cols = NULL, *rows = NULL;
            if (lexer_match(&p->lex, TOK_LPRINT)) return parse_setting(p, "WIDTH LPRINT", line);
            if (lexer_match(&p->lex, TOK_HASH)) {       /* WIDTH #n, w */
                expr_t *e[2] = { parse_expr(p), NULL };
                if (!e[0] || !expect(p, TOK_COMMA) || !(e[1] = parse_expr(p))) { expr_free(e[0]); return NULL; }
                return setting_of(p, "WIDTH FILE", e, 2, line);
            }
            if (!lexer_check(&p->lex, TOK_COMMA) && !(cols = parse_expr(p))) return NULL;
            if (lexer_match(&p->lex, TOK_COMMA) && !(rows = parse_expr(p))) { expr_free(cols); return NULL; }
            if (!cols && !rows) { parser_error(p, ERR_SYNTAX); return NULL; }
            if (cols && rows && expr_is_text(cols)) {
                expr_t *e[2] = { cols, rows };
                return setting_of(p, "WIDTH DEVICE", e, 2, line);
            }
            stmt_t *s = stmt_alloc(STMT_WIDTH, line);
            if (!s) { expr_free(cols); expr_free(rows); parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            s->width_stmt.columns = cols;
            s->width_stmt.rows = rows;
            return s;
        }

        case TOK_FIELD: return parse_field(p);

        case TOK_CHAIN: case TOK_PLAY: {
            /* Single string-expr argument, no-op */
            int line = tok->line;
            if (tok->type == TOK_PLAY) {
                stmt_t *ev = parse_event_set(p);
                if (ev) return ev;
            }
            {
                stmt_t *ch = stmt_alloc(tok->type == TOK_PLAY ? STMT_PLAY : STMT_CHAIN, line);
                if (!ch) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
                lexer_skip(&p->lex);
                ch->shell_stmt.command = parse_expr(p);
                if (!ch->shell_stmt.command) { stmt_free(ch); return NULL; }
                return ch;
            }
        }

        case TOK_SOUND: {
            int line = tok->line;
            stmt_t *so = stmt_alloc(STMT_SOUND, line);
            if (!so) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            lexer_skip(&p->lex);
            so->event.n = parse_expr(p);
            if (!so->event.n || !expect(p, TOK_COMMA)) { stmt_free(so); return NULL; }
            so->event.value = parse_expr(p);
            if (!so->event.value) { stmt_free(so); return NULL; }
            return so;
        }

        case TOK_PCOPY: {
            int line = tok->line;
            expr_t *e[2];
            lexer_skip(&p->lex);
            if (!(e[0] = parse_expr(p))) return NULL;
            if (!expect(p, TOK_COMMA) || !(e[1] = parse_expr(p))) { expr_free(e[0]); return NULL; }
            return setting_of(p, "PCOPY", e, 2, line);
        }

        case TOK_KEY: {
            /* KEY(n) ON|OFF|STOP; KEY LIST; KEY n, s$; KEY ON and KEY OFF,
             * the last row with the keys' texts */
            int line = tok->line;
            stmt_t *ev = parse_event_set(p);
            if (ev) return ev;
            lexer_skip(&p->lex);
            {
                int a = event_action(p);
                if (a >= 0) {
                    expr_t *e = expr_literal(val_integer(a == EV_ON), line);
                    return setting_of(p, "KEY LINE", &e, 1, line);
                }
            }
            if (lexer_check(&p->lex, TOK_LIST) ||
                (lexer_check(&p->lex, TOK_IDENT) && strcmp(lexer_peek(&p->lex)->text, "LIST") == 0)) {
                lexer_skip(&p->lex);
                return stmt_alloc(STMT_KEY_LIST, line);
            }
            ev = stmt_alloc(STMT_KEY_SET, line);
            if (!ev) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            ev->event.n = parse_expr(p);
            if (!ev->event.n || !expect(p, TOK_COMMA)) { stmt_free(ev); return NULL; }
            ev->event.value = parse_expr(p);
            if (!ev->event.value) { stmt_free(ev); return NULL; }
            return ev;
        }

        case TOK_PALETTE: {
            /* PALETTE attr, value; PALETTE alone, the default back; PALETTE
             * USING a: a value for each attribute, kept as a PUT of its own */
            int line = tok->line;
            lexer_skip(&p->lex);
            if (lexer_match(&p->lex, TOK_USING)) {
                stmt_t *u = stmt_alloc(STMT_GFX_PUT, line);
                if (!u) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
                u->gfx.box = GFX_PALETTE;
                if (!parse_gfx_array(p, u)) { stmt_free(u); return NULL; }
                return u;
            }
            stmt_t *s = stmt_alloc(STMT_PALETTE, line);
            if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            if (at_stmt_end(p)) return s;   /* x1 == NULL: restore default */
            s->gfx.x1 = parse_expr(p);
            if (!s->gfx.x1) { stmt_free(s); return NULL; }
            if (!expect(p, TOK_COMMA)) { stmt_free(s); return NULL; }
            s->gfx.color = parse_expr(p);
            if (!s->gfx.color) { stmt_free(s); return NULL; }
            return s;
        }

        case TOK_WAIT:                  /* WAIT port, and [, xor] */
        case TOK_OUT: {                 /* OUT port, value (machine.c's devices) */
            int line = tok->line, wait = tok->type == TOK_WAIT;
            lexer_skip(&p->lex);
            stmt_t *s = stmt_alloc(wait ? STMT_WAIT : STMT_OUT, line);
            if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            if (!(s->port_stmt.port = parse_expr(p)) || !expect(p, TOK_COMMA) ||
                !(s->port_stmt.a = parse_expr(p)) ||
                (wait && lexer_match(&p->lex, TOK_COMMA) && !(s->port_stmt.b = parse_expr(p)))) {
                stmt_free(s);
                return NULL;
            }
            return s;
        }

        case TOK_COMMON: {
            /* COMMON [SHARED] var [, var, ...]: CHAIN's; x AS type in it
             * declares x, and COMMON SHARED's variables are the main
             * program's in every SUB and FUNCTION, as DIM SHARED's -- an
             * array, a(), is made by its DIM */
            int line = tok->line, shared;
            stmt_t *head = NULL, *tail = NULL, *arrays = NULL, *list;
            lexer_skip(&p->lex);
            shared = lexer_match(&p->lex, TOK_SHARED);
            int named = lexer_match(&p->lex, TOK_SLASH);
            if (named && (!expect(p, TOK_IDENT) || !expect(p, TOK_SLASH))) return NULL;
            if (!(list = parse_common_list(p, line))) return NULL;
            list->common.named = named;
            stmt_append(&head, &tail, list);
            int items = 0;
            do {
                if (lexer_check(&p->lex, TOK_IDENT)) {
                    lexer_t at = p->lex;
                    int array, as;
                    lexer_skip(&p->lex);
                    array = lexer_check(&p->lex, TOK_LPAREN);
                    as = lexer_check(&p->lex, TOK_AS);
                    if (!array && items < list->common.n) list->common.as[items].declared = shared || as;
                    items++;
                    if (!shared && !array && !as) continue;     /* (a name, its type its own) */
                    lexer_back(&p->lex, &at);
                    if (!array) {
                        stmt_t *d = parse_dim_one(p, 0, 0, shared, line);
                        if (!d) { stmt_free(head); stmt_free(arrays); return NULL; }
                        stmt_append(&head, &tail, d);
                        continue;
                    }
                    /* an array, a(): the main program's in every SUB and
                     * FUNCTION, as SHARED a() says in one -- a SHARED at
                     * the module's level, which QBasic has no other way
                     * to write; its DIM comes after */
                    if (shared && !arrays && !(arrays = stmt_shared(line))) {
                        stmt_free(head);
                        parser_error(p, ERR_OUT_OF_MEMORY);
                        return NULL;
                    }
                    if (!common_array(p, arrays, shared, items <= list->common.n ? &list->common.as[items - 1] : NULL)) {
                        stmt_free(head);
                        stmt_free(arrays);
                        return NULL;
                    }
                    continue;
                }
                parser_error_detail(p, ERR_SYNTAX, "Expected variable");
                stmt_free(head);
                stmt_free(arrays);
                return NULL;
            } while (lexer_match(&p->lex, TOK_COMMA));
            common_names(p, list);
            if (arrays) stmt_append(&head, &tail, arrays);
            return head ? head : stmt_alloc(STMT_NOOP, line);
        }

        case TOK_CLEAR: {
            /* CLEAR [, himem [, stack]] — reset all variables */
            int line = tok->line;
            lexer_skip(&p->lex);
            stmt_t *s = stmt_alloc(STMT_CLEAR, line);
            if (!s) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            expr_t **arg[3] = { &s->port_stmt.port, &s->port_stmt.a, &s->port_stmt.b };
            for (int i = 0; i < 3; i++) {
                if (i == 0 && at_stmt_end(p)) break;
                if (i < 2 && lexer_match(&p->lex, TOK_COMMA)) continue;
                if (!(*arg[i] = parse_expr(p))) { stmt_free(s); return NULL; }
                if (i == 2 || !lexer_match(&p->lex, TOK_COMMA)) break;
            }
            return s;
        }

        case TOK_ENVIRON: {
            /* ENVIRON "NAME=VALUE" */
            int line = tok->line;
            lexer_skip(&p->lex);
            return parse_setting(p, "ENVIRON", line);
        }

        case TOK_VIEW: {
            int line = tok->line;
            lexer_skip(&p->lex);
            if (!lexer_check(&p->lex, TOK_PRINT))
                return parse_view_window(p, STMT_VIEW, line);
            /* VIEW PRINT [top TO bottom]: the text viewport */
            lexer_match(&p->lex, TOK_PRINT);
            stmt_t *vs = stmt_alloc(STMT_VIEW_PRINT, line);
            if (!vs) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            if (!at_stmt_end(p)) {
                if (!(vs->width_stmt.columns = parse_expr(p)) || !expect(p, TOK_TO) ||
                    !(vs->width_stmt.rows = parse_expr(p))) {
                    stmt_free(vs);
                    return NULL;
                }
            }
            return vs;
        }

        case TOK_RUN: {                 /* RUN: the program again (QuickBASIC) */
            int line = tok->line;
            stmt_t *r;
            lexer_skip(&p->lex);
            if (!(r = stmt_alloc(STMT_RUN, line))) { parser_error(p, ERR_OUT_OF_MEMORY); return NULL; }
            if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
                token_t num = lexer_next(&p->lex);
                int_label(r->run_stmt.label, num.ival);
            } else if (!at_stmt_end(p) && !(r->run_stmt.file = parse_expr(p))) {
                stmt_free(r);
                return NULL;
            }
            return r;
        }

        case TOK_GOTO: {
            int line = tok->line;
            lexer_skip(&p->lex);
            char label_name[64];
            if (lexer_check(&p->lex, TOK_DOUBLE_LIT)) {      /* GOTO 1.1 */
                token_t num = lexer_next(&p->lex);
                ast_name_copy(label_name, num.text);
            } else if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
                token_t num = lexer_next(&p->lex);
                int_label(label_name, num.ival);
            } else if (lexer_check(&p->lex, TOK_IDENT)) {
                token_t label = lexer_next(&p->lex);
                strncpy(label_name, label.text, 63);
                label_name[63] = '\0';
            } else {
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            return stmt_goto(label_name, line);
        }

        case TOK_GOSUB: {
            int line = tok->line;
            lexer_skip(&p->lex);
            char label_name[64];
            if (lexer_check(&p->lex, TOK_DOUBLE_LIT)) {
                token_t num = lexer_next(&p->lex);
                ast_name_copy(label_name, num.text);
            } else if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
                token_t num = lexer_next(&p->lex);
                int_label(label_name, num.ival);
            } else if (lexer_check(&p->lex, TOK_IDENT)) {
                token_t label = lexer_next(&p->lex);
                strncpy(label_name, label.text, 63);
                label_name[63] = '\0';
            } else {
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            return stmt_gosub(label_name, line);
        }

        case TOK_RETURN: {
            lexer_skip(&p->lex);
            /* RETURN [label | linenumber] */
            char rlbuf[64] = "";
            if (lexer_check(&p->lex, TOK_IDENT) || lexer_check(&p->lex, TOK_NAME)) {
                token_t lt = lexer_next(&p->lex);
                strncpy(rlbuf, lt.text, 63);
                rlbuf[63] = '\0';
            } else if (lexer_check(&p->lex, TOK_INTEGER_LIT)) {
                token_t lt = lexer_next(&p->lex);
                snprintf(rlbuf, sizeof(rlbuf), "%s", lt.text);
            }
            return stmt_return(rlbuf[0] ? rlbuf : NULL, tok->line);
        }

        case TOK_LET: {
            lexer_skip(&p->lex);
            if (!lexer_check(&p->lex, TOK_IDENT)) {
                parser_error(p, ERR_SYNTAX); return NULL;
            }
            token_t var = lexer_next(&p->lex);
            if (ast_setting(var.text)) lexer_note(&p->lex, "name", "LET %s =, which is no variable", var.text);
            stmt_t *as = parse_assignment(p, &var);
            if (as && as->type == STMT_CALL && !ast_setting(as->call_stmt.name)) {   /* LET F(1) with no = */
                stmt_free(as);
                as = NULL;
            }
            if (!as && p->error == ERR_NONE)
                parser_error(p, ERR_SYNTAX);
            return as;
        }

        case TOK_END: {
            /* Check for END SUB, END FUNCTION, END IF, END SELECT —
               if none match, it's a bare END (halt) */
            if (check_end_keyword(p, TOK_DEF)) {
                parser_error_detail(p, ERR_SYNTAX, "END DEF without DEF");
                return NULL;
            }
            /* (the block's own parser takes its END: one that comes here
             * ends nothing) */
            static const struct { token_type_t kw; const char *what; } ends[] = {
                { TOK_SUB, "END SUB without SUB" }, { TOK_FUNCTION, "END FUNCTION without FUNCTION" },
                { TOK_IF, "END IF without IF" }, { TOK_SELECT, "END SELECT without SELECT" },
                { TOK_TYPE, "END TYPE without TYPE" },
            };
            for (int i = 0; i < (int)(sizeof ends / sizeof ends[0]); i++)
                if (check_end_keyword(p, ends[i].kw)) {
                    parser_error_detail(p, ERR_SYNTAX, ends[i].what);
                    return NULL;
                }
            lexer_skip(&p->lex);
            return stmt_end(tok->line);
        }

        case TOK_REM:
        case TOK_EOL:
            lexer_skip(&p->lex);
            return stmt_alloc(STMT_REM, tok->line);

        case TOK_IDENT: {
            int numbered = p->lex.prev_first &&
                           (p->lex.prev == TOK_INTEGER_LIT || p->lex.prev == TOK_DOUBLE_LIT);
            token_t var = lexer_next(&p->lex);
            /* WINDOW [[SCREEN] (x1, y1)-(x2, y2)] (not a keyword: before name(...)) */
            if (strcmp(var.text, "WINDOW") == 0 && (at_stmt_end(p) || lexer_check(&p->lex, TOK_SCREEN) ||
                                                    lexer_check(&p->lex, TOK_LPAREN)))
                return parse_view_window(p, STMT_WINDOW, var.line);
            /* ident = expr, ident.field = expr, ident(...) [= expr] */
            if (lexer_check(&p->lex, TOK_EQ) || lexer_check(&p->lex, TOK_DOT) ||
                lexer_check(&p->lex, TOK_LPAREN))
                return parse_assignment(p, &var);
            /* Label: ident: at the start of a line or after its number
             * (elsewhere a SUB called with no arguments, the : between
             * statements), and no word of the language: STOP: */
            if ((var.first || numbered) && lexer_check(&p->lex, TOK_COLON) && !word_reserved(var.text)) {
                if (var.suffix && var.suffix != '!')
                    parser_error_detail(p, ERR_UNEXPECTED_TOKEN, "a type character on a label");
                lexer_skip(&p->lex);
                return stmt_label(var.text, var.line);
            }
            /* STOP and SYSTEM: a program run from a file ends, as at END
             * (STOP's "Break" is the QuickBASIC editor's) */
            if (strcmp(var.text, "STOP") == 0 || strcmp(var.text, "SYSTEM") == 0)
                return stmt_end(var.line);
            /* TRON, TROFF: the QuickBASIC editor shows the statements
             * run; a program run from a file prints nothing (TRACE ON does) */
            if ((strcmp(var.text, "TRON") == 0 || strcmp(var.text, "TROFF") == 0) && at_stmt_end(p))
                return stmt_alloc(STMT_REM, var.line);
            if (strcmp(var.text, "RESET") == 0 && at_stmt_end(p))      /* (CLOSE, every file) */
                return stmt_close(NULL, var.line);
            if ((strcmp(var.text, "LOCK") == 0 || strcmp(var.text, "UNLOCK") == 0) && !lexer_check(&p->lex, TOK_EQ) &&
                !lexer_check(&p->lex, TOK_LPAREN) && !at_stmt_end(p))
                return parse_lock(p, var.line);
            if (strcmp(var.text, "FILES") == 0 && !lexer_check(&p->lex, TOK_EQ) && !lexer_check(&p->lex, TOK_LPAREN)) {
                expr_t *e = NULL;
                if (!at_stmt_end(p) && !(e = parse_expr(p))) return NULL;
                return setting_of(p, "FILES", &e, 1, var.line);
            }
            /* OPTION BASE */
            if (strcmp(var.text, "OPTION") == 0) {
                module_only(p, "OPTION BASE");
                return parse_option(p, var.line);
            }
            /* Implicit call: ident [args] */
            return parse_implicit_call(p, var.text, var.line);
        }

        default:
            if (tok->type == TOK_EOF) return NULL;
            {
                char detail[128];
                const char *got = token_type_name(tok->type);
                snprintf(detail, sizeof(detail), "Unexpected %s", got);
                parser_error_detail(p, ERR_SYNTAX, detail);
            }
            return NULL;
    }
}

/* --- SLOW BASIC's names in a QuickBASIC program --- */

static int name_char(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '.';
}

static const char *skip_blanks(const char *s) {
    while (*s == ' ' || *s == '\t') s++;
    return s;
}

/* past the string at s: its closing quote, or the end of the line */
static const char *past_string(const char *s) {
    s++;
    while (*s && *s != '"' && *s != '\n') s++;
    return *s == '"' ? s + 1 : s;
}

/* past the ) of the ( at s; NULL when the line ends first */
static const char *past_parens(const char *s) {
    int depth = 0;
    for (; *s && *s != '\n'; s++) {
        if (*s == '"') { s = past_string(s); if (s[-1] != '"') return NULL; s--; }
        else if (*s == '(') depth++;
        else if (*s == ')' && --depth == 0) return s + 1;
    }
    return NULL;
}

static int word_in(const char *w, const char *const *list) {
    for (; *list; list++)
        if (strcmp(w, *list) == 0) return 1;
    return 0;
}

/* what a word tells own_names */
enum { W_NONE, W_DECLARES, W_STARTS, W_PROC, W_REM, W_DATA, W_SPLIT, W_EXT };
static int own_word(const char *w) {
    static const char *const declares[] = { "DIM", "REDIM", "SHARED", "STATIC", "COMMON", "ERASE",
                                            "READ", "INPUT", "SWAP", "LSET", "RSET", NULL };
    static const char *const starts[] = { "THEN", "ELSE", "LET", NULL };
    static const char *const procs[] = { "SUB", "FUNCTION", NULL };
    if (strcmp(w, "REM") == 0) return W_REM;
    if (strcmp(w, "DATA") == 0) return W_DATA;
    if (strcmp(w, "SPLIT") == 0) return W_SPLIT;
    return word_in(w, declares) ? W_DECLARES : word_in(w, starts) ? W_STARTS :
           word_in(w, procs) ? W_PROC : builtin_extension(w) ? W_EXT : W_NONE;
}

/* Read the program's text for the extension functions' names (MAX,
 * ROUND, TRIM$) it uses as its own: an array's element stored into (max(i)
 * = 1, READ max(i)), an array declared or passed whole (max()), a SUB's or
 * FUNCTION's name.  Those are no builtins in it (builtin_own).  *split: it
 * has a SUB SPLIT.  Every program is read so each time it is loaded, and
 * nearly none has such a name: the first pass looks for one, at a few
 * instructions a character. */
static void own_names(const char *text, int *split, int *func) {
    int depth = 0, start = 1, targets = 0, proc = 0, any = 0;
    const char *s;
    char w[68];
    static unsigned char first[256];        /* the letters such a name begins with: 2; a name's character: 1 */
    *split = 0;
    builtin_own_none();
    if (!first['S']) {
        builtin_extension_letters(first);
        first['S'] = first['s'] = first['F'] = first['f'] = 1;
        for (int c = 1; c < 256; c++) first[c] = (unsigned char)(first[c] * 2 | (c < 128 && name_char((char)c)));
    }
    *func = 0;
    for (s = text; *s && !any; ) {
        if (first[(unsigned char)*s] & 2) {
            int n = 0;
            for (; name_char(s[n]) && n < 12; n++)
                w[n] = s[n] >= 'a' && s[n] <= 'z' ? (char)(s[n] - 32) : s[n];
            if (n > 2 && n < 12) {
                w[n] = '\0';
                if (n == 8 && strcmp(w, "FUNCTION") == 0) *func = 1;
                any = strcmp(w, "SPLIT") == 0 || builtin_extension(w);
                if (s[n] == '$') { w[n] = '$'; w[n + 1] = '\0'; any |= builtin_extension(w); }
            }
        }
        while (first[(unsigned char)*s] & 1) s++;
        while (*s && !(first[(unsigned char)*s] & 1)) s++;
    }
    if (!any) return;
    *func = 1;                          /* (it may come further on) */
    for (s = text; *s; ) {
        if (*s == '\n' || *s == ':') { start = 1; depth = targets = proc = 0; s++; continue; }
        if (*s == '"') { s = past_string(s); start = 0; continue; }
        if (*s == '\'') { while (*s && *s != '\n') s++; continue; }
        if (*s == ' ' || *s == '\t' || *s == '\r') { s++; continue; }
        if (!name_char(*s)) {
            if (*s == '(') depth++;
            if (*s == ')') depth--;
            start = 0;
            s++;
            continue;
        }
        int n = 0, k, digits = *s >= '0' && *s <= '9';
        for (; name_char(*s); s++)
            if (n < 64) w[n++] = *s >= 'a' && *s <= 'z' ? (char)(*s - 32) : *s;
        if (digits) continue;                       /* (a line's number: a statement may follow) */
        if (*s == '$') w[n++] = *s;
        w[n] = '\0';
        if (*s == '$' || *s == '%' || *s == '&' || *s == '!' || *s == '#') s++;
        k = own_word(w);
        if (k == W_REM || (start && k == W_DATA)) {
            while (*s && *s != '\n' && (k == W_REM || *s != ':')) s++;
            continue;
        }
        if (proc) {
            builtin_own(w);
            if (k == W_SPLIT) *split = 1;
            proc = 0;
        } else if (k == W_DECLARES) targets = 1;
        else if (k == W_PROC) proc = 1;
        else if (k == W_EXT) {
            const char *a = skip_blanks(s), *b;
            if (*a == '(' && (b = past_parens(a)) != NULL &&
                ((targets && depth == 0) || *skip_blanks(a + 1) == ')' ||
                 (start && *skip_blanks(b) == '=')))
                builtin_own(w);
        }
        start = k == W_STARTS;
    }
}

/* --- Public API --- */

void parser_init(parser_t *p, const char *src, int start_line) {
    lexer_init(&p->lex, src, start_line);
    own_names(src, &p->lex.own_split, &p->has_func);
    p->error = ERR_NONE;
    p->error_line = 0;
    p->error_detail[0] = '\0';
    p->nrecords = 0;
    p->ncommons = 0;
    p->common_arrays = NULL;
    p->ncommon_arrays = 0;
    for (int i = 0; i < 26; i++) p->deftype[i] = VAL_SINGLE;
    p->decls = NULL;
    p->funcs = NULL;
    p->nfuncs = 0;
    p->func_now = NULL;
    p->fields = NULL;
    p->nfields = 0;
    p->ndecls = p->capdecls = 0;
    p->scope = -1;
    p->scope_consts = 0;
    p->was_const = 0;
    p->array_word = 0;
    p->consts = NULL;
    p->nconsts = p->capconsts = 0;
    p->blocks = p->in_def_fn = p->in_proc = p->unended = p->wide_calls = p->explicit_names = 0;
    p->in_do = p->in_while = p->expr_depth = p->expr_length = 0;
}

/* --- SUB ... STATIC: every variable of its own kept, as a STATIC list
 * of them at its start says (the program read, its procedures known); and a
 * DEF FN's names the main program's, as a SHARED list says --- */

/* (add is told each name used as a variable or an array; line is the
 * statement's, s; whole: a() alone is told too) */
typedef struct statics {
    const stmt_t *prog, *def, *s;
    stmt_t *list;
    void (*add)(struct statics *st, const char *name, int array);
    int whole;
    const expr_t *bare;         /* LBOUND's array, its name alone (an EXPR_VARIABLE) */
} statics_t;

static int is_proc_name(const stmt_t *prog, const char *name) {
    char bare[64];
    for (const stmt_t *s = prog; s; s = s->next)
        if ((s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) &&
            (strcmp(s->proc_def.name, name) == 0 ||
             (ast_name_bare(s->proc_def.name, bare) && strcmp(bare, name) == 0)))
            return 1;
    return 0;
}

/* name, no array's, is a function's or the language's own */
static int no_variable(const stmt_t *prog, const char *name) {
    return builtin_bare(name) || strncmp(name, "FN", 2) == 0 || is_proc_name(prog, name) ||
           strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0;
}

/* name (NAME() for an array) to the procedure's STATIC list, unless it is
 * not one of its own variables */
static void statics_add(statics_t *st, const char *name, int array) {
    const stmt_t *def = st->def;
    char bare[64], a[68];
    if (!array) {
        if (no_variable(st->prog, name)) return;
        if (ast_name_bare(def->proc_def.name, bare) && strcmp(bare, name) == 0) return;
    }
    if (strcmp(def->proc_def.name, name) == 0) return;
    for (int i = 0; i < def->proc_def.nparams; i++)
        if (strcmp(def->proc_def.params[i], name) == 0 && (!array || !def->proc_def.is_def_fn)) return;
    snprintf(a, sizeof a, array ? "%s()" : "%s", name);
    if (is_own_name(def, a)) return;
    for (const stmt_t *s = st->prog; s; s = s->next)   /* (the module's CONSTs and DIM SHAREDs) */
        if ((s->type == STMT_CONST && strcmp(s->const_stmt.name, a) == 0) ||
            (s->type == STMT_DIM && s->dim_stmt.shared && array && strcmp(s->dim_stmt.name, name) == 0) ||
            (s->type == STMT_DIM_SCALAR && s->dim_scalar.shared && strcmp(s->dim_scalar.name, a) == 0) ||
            (s->type == STMT_DIM_AS_TYPE && s->dim_as_type.shared && strcmp(s->dim_as_type.name, a) == 0))
            return;
        else if (s->type == STMT_SHARED)                /* (COMMON SHARED's) */
            for (int i = 0; i < s->shared.nvars; i++)
                if (strcmp(s->shared.varnames[i], a) == 0) return;
    for (stmt_t *l = st->list; l; l = l->next)
        for (int i = 0; i < l->shared.nvars; i++)
            if (strcmp(l->shared.varnames[i], a) == 0) return;
    if (!st->list) {
        stmt_t *l = def->proc_def.is_def_fn ? stmt_shared(def->line) : stmt_static_decl(def->line);
        if (!l) return;
        l->next = st->list;
        st->list = l;
    }
    stmt_shared_add(st->list, a, 0);
}

static void statics_expr(expr_t *e, void *ctx) {
    statics_t *st = ctx;
    if (e->type == EXPR_VARIABLE && e != st->bare) st->add(st, e->var.name, 0);
    if (e->type == EXPR_FIELD_ACCESS && !e->field.elem) st->add(st, e->field.var_name, 0);
    if (e->type == EXPR_CALL && (e->call.nargs || st->whole)) {
        const char *name = e->call.name;        /* (an array used: DIMmed or not) */
        if (strcmp(name, "LBOUND") == 0 || strcmp(name, "UBOUND") == 0 || strcmp(name, "JOIN$") == 0) {
            if (e->call.nargs > 0 && e->call.args[0]->type == EXPR_VARIABLE) {
                st->bare = e->call.args[0];
                st->add(st, st->bare->var.name, 1);
            }
        } else if (strncmp(name, "FN", 2) != 0 && !builtin_exists(name) && !is_proc_name(st->prog, name))
            st->add(st, name, 1);
    }
}
static void statics_top(expr_t *e, void *ctx) { expr_walk(e, statics_expr, ctx); }

static void statics_walk(statics_t *st, stmt_t *s) {
    for (; s; s = s->next) {
        st->s = s;
        stmt_exprs(s, statics_top, st);
        switch (s->type) {
            case STMT_ASSIGN: st->add(st, s->assign.name, 0); break;
            case STMT_FOR: st->add(st, s->for_stmt.var_name, 0); statics_walk(st, s->for_stmt.body); break;
            case STMT_INPUT: case STMT_LINE_INPUT_CONSOLE:
                for (int i = 0; i < s->input.nvars; i++)
                    if (!s->input.targets[i]) st->add(st, s->input.varnames[i], 0);
                break;
            case STMT_READ:
                for (int i = 0; i < s->read_stmt.nvars; i++)
                    if (!s->read_stmt.targets[i]) st->add(st, s->read_stmt.varnames[i], 0);
                break;
            case STMT_INPUT_FILE: case STMT_LINE_INPUT:
                for (int i = 0; i < s->input_file.nvars; i++)
                    if (!s->input_file.targets[i]) st->add(st, s->input_file.varnames[i], 0);
                break;
            case STMT_DIM_SCALAR: st->add(st, s->dim_scalar.name, 0); break;
            case STMT_DIM: if (!s->dim_stmt.shared) st->add(st, s->dim_stmt.name, 1); break;
            case STMT_ARRAY_ASSIGN: st->add(st, s->array_assign.name, 1); break;
            case STMT_ERASE:
                for (int i = 0; i < s->erase_stmt.nnames; i++) st->add(st, s->erase_stmt.names[i], 1);
                break;
            case STMT_SPLIT: st->add(st, s->split.array_name, 1); break;
            case STMT_FIELD_ASSIGN: if (!s->field_assign.elem) st->add(st, s->field_assign.var_name, 0); break;
            case STMT_MID_ASSIGN: if (!s->mid_assign.target) st->add(st, s->mid_assign.var_name, 0); break;
            case STMT_LSET: case STMT_RSET: case STMT_FIELD: if (!s->lrset.target) st->add(st, s->lrset.varname, 0); break;
            case STMT_GET: case STMT_PUT:
                if (!s->get_put_stmt.target && s->get_put_stmt.varname[0]) st->add(st, s->get_put_stmt.varname, 0);
                break;
            case STMT_IF: statics_walk(st, s->if_stmt.then_body); statics_walk(st, s->if_stmt.else_body); break;
            case STMT_WHILE: statics_walk(st, s->while_stmt.body); break;
            case STMT_DO_LOOP: statics_walk(st, s->do_loop.body); break;
            case STMT_SELECT:
                for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) statics_walk(st, c->body);
                break;
            default: break;
        }
    }
}

/* --- OPTION EXPLICIT: every variable and array declared, somewhere in its
 * own program or procedure, or SHARED with it; the first that is not is
 * the program's error, before it runs --- */

typedef struct { char (*v)[68]; int n, cap; } nameset_t;

typedef struct {
    statics_t st;               /* (first: the walk's) */
    parser_t *p;
    nameset_t main, own;        /* declared in the main program, and here */
    int shared;                 /* the first of main's that procedures have too */
} explicit_t;

static void name_put(nameset_t *d, const char *name, int array) {
    if (d->n == d->cap) {
        int cap = d->cap ? d->cap * 2 : 64;
        void *v = realloc(d->v, (size_t)cap * sizeof *d->v);
        if (!v) { fprintf(stderr, "sbasic: out of memory\n"); exit(1); }
        d->v = v;
        d->cap = cap;
    }
    snprintf(d->v[d->n++], sizeof *d->v, array ? "%s()" : "%s", name);
}

static int name_in(const nameset_t *d, int from, const char *name) {
    for (int i = from; i < d->n; i++)
        if (strcmp(d->v[i], name) == 0) return 1;
    return 0;
}

/* the names a statement declares; those of the main program that its
 * procedures have too (shared), or the others */
typedef struct { nameset_t *to; int shared; } declare_t;

static void declare_stmt(stmt_t *s, void *ctx) {
    declare_t *d = ctx;
    switch (s->type) {
        case STMT_DIM: if (s->dim_stmt.shared == d->shared) name_put(d->to, s->dim_stmt.name, 1); break;
        case STMT_DIM_SCALAR: if (s->dim_scalar.shared == d->shared) name_put(d->to, s->dim_scalar.name, 0); break;
        case STMT_DIM_AS_TYPE: if (s->dim_as_type.shared == d->shared) name_put(d->to, s->dim_as_type.name, 0); break;
        case STMT_CONST: if (d->shared) name_put(d->to, s->const_stmt.name, 0); break;
        case STMT_SHARED: case STMT_STATIC:     /* (the main program's: COMMON SHARED) */
            for (int i = 0; d->shared && i < s->shared.nvars; i++) name_put(d->to, s->shared.varnames[i], 0);
            break;
        case STMT_COMMON:
            for (int i = 0; !d->shared && i < s->common.n; i++)
                name_put(d->to, s->common.names[i], s->common.is_array[i]);
            break;
        case STMT_SPLIT: if (!d->shared) name_put(d->to, s->split.array_name, 1); break;
        default: break;
    }
}

static void explicit_fail(explicit_t *x, const char *name) {
    if (x->p->error != ERR_NONE) return;
    parser_error_detail(x->p, ERR_UNDEFINED_VAR, name);
    x->p->error_line = x->st.s->line;
}

static void explicit_add(statics_t *st, const char *name, int array) {
    explicit_t *x = (explicit_t *)st;
    const stmt_t *def = st->def, *s = st->s;
    char a[68], bare[64];
    if (!array && no_variable(st->prog, name)) return;
    if (def && !array && (strcmp(def->proc_def.name, name) == 0 ||
                          (ast_name_bare(def->proc_def.name, bare) && strcmp(bare, name) == 0))) return;
    for (int i = 0; s->type == STMT_DEF_FN && i < s->def_fn.nparams; i++)
        if (!array && strcmp(s->def_fn.params[i], name) == 0) return;
    for (int i = 0; def && i < def->proc_def.nparams; i++)
        if ((int)(def->proc_def.param_arrays >> i & 1) == array && strcmp(def->proc_def.params[i], name) == 0) return;
    snprintf(a, sizeof a, array ? "%s()" : "%s", name);
    if (name_in(&x->own, 0, a) ||
        name_in(&x->main, def && !def->proc_def.is_def_fn ? x->shared : 0, a)) return;
    explicit_fail(x, a);
}

/* a SHARED list's names are the main program's, declared there */
static void explicit_shared(stmt_t *s, void *ctx) {
    explicit_t *x = ctx;
    if (s->type != STMT_SHARED) return;
    x->st.s = s;
    for (int i = 0; i < s->shared.nvars; i++)
        if (!name_in(&x->main, 0, s->shared.varnames[i])) explicit_fail(x, s->shared.varnames[i]);
}

static void explicit_check(parser_t *p, stmt_t *prog) {
    explicit_t x;
    declare_t d = { &x.main, 0 };
    memset(&x, 0, sizeof x);
    x.st.prog = prog;
    x.st.add = explicit_add;
    x.st.whole = 1;
    x.p = p;
    stmts_walk(prog, declare_stmt, &d);
    for (stmt_t *s = prog; s; s = s->next)      /* (a DEF FN's are the main program's) */
        if (s->type == STMT_FUNC_DEF && s->proc_def.is_def_fn) stmts_walk(s->proc_def.body, declare_stmt, &d);
    x.shared = x.main.n;
    d.shared = 1;
    stmts_walk(prog, declare_stmt, &d);
    statics_walk(&x.st, prog);
    for (stmt_t *s = prog; s && p->error == ERR_NONE; s = s->next) {
        if (s->type != STMT_SUB_DEF && s->type != STMT_FUNC_DEF) continue;
        x.st.def = s;
        x.own.n = 0;
        d.to = &x.own;
        for (d.shared = 0; d.shared < 2; d.shared++) stmts_walk(s->proc_def.body, declare_stmt, &d);
        if (!s->proc_def.is_def_fn) stmts_walk(s->proc_def.body, explicit_shared, &x);
        statics_walk(&x.st, s->proc_def.body);
    }
    free(x.main.v);
    free(x.own.v);
}

/* fn on every expression of a list of statements, those in its blocks too */
static void list_exprs(stmt_t *s, void (*fn)(expr_t *, void *), void *ctx) {
    for (; s; s = s->next) {
        stmt_exprs(s, fn, ctx);
        switch (s->type) {
            case STMT_IF: list_exprs(s->if_stmt.then_body, fn, ctx); list_exprs(s->if_stmt.else_body, fn, ctx); break;
            case STMT_FOR: list_exprs(s->for_stmt.body, fn, ctx); break;
            case STMT_WHILE: list_exprs(s->while_stmt.body, fn, ctx); break;
            case STMT_DO_LOOP: list_exprs(s->do_loop.body, fn, ctx); break;
            case STMT_SUB_DEF: case STMT_FUNC_DEF: list_exprs(s->proc_def.body, fn, ctx); break;
            case STMT_SELECT:
                for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) list_exprs(c->body, fn, ctx);
                break;
            default: break;
        }
    }
}

/* --- more than 8 in name(...): a FUNCTION's arguments, or too many for an
 * array's subscripts --- */

typedef struct { const stmt_t *prog; const expr_t *bad; } wide_t;

static void wide_expr(expr_t *e, void *ctx) {
    wide_t *w = ctx;
    if (e->type == EXPR_CALL && e->call.nargs > 8 && !w->bad && !is_proc_name(w->prog, e->call.name) &&
        strncmp(e->call.name, "FN", 2) != 0 && !builtin_exists(e->call.name))
        w->bad = e;
}
static void wide_top(expr_t *e, void *ctx) { expr_walk(e, wide_expr, ctx); }

static void wide_check(parser_t *p, stmt_t *prog) {
    wide_t w = { prog, NULL };
    list_exprs(prog, wide_top, &w);
    if (!w.bad) return;
    parser_error_detail(p, ERR_SYNTAX, "more than 8 subscripts");
    p->error_line = w.bad->line;
}

/* --- a DEF FN = expr that a procedure uses: made one of several lines, for
 * its names are the main program's there too (QBasic), not the caller's ---
 * and so on, for those its own expression uses --- */

typedef struct { const char *name; int used; } fn_used_t;

static void fn_used_expr(expr_t *e, void *ctx) {
    fn_used_t *u = ctx;
    if ((e->type == EXPR_VARIABLE && strcmp(e->var.name, u->name) == 0) ||
        (e->type == EXPR_CALL && strcmp(e->call.name, u->name) == 0)) u->used = 1;
}
static void fn_used_top(expr_t *e, void *ctx) { expr_walk(e, fn_used_expr, ctx); }

static int def_fn_spread(stmt_t **prog) {
    int again = 0;
    for (stmt_t **at = prog; *at; at = &(*at)->next) {
        stmt_t *s = *at, *f, *b;
        fn_used_t u = { s->def_fn.name, 0 };
        if (s->type != STMT_DEF_FN) continue;
        for (stmt_t *d = *prog; d && !u.used; d = d->next)
            if (d->type == STMT_SUB_DEF || d->type == STMT_FUNC_DEF) list_exprs(d->proc_def.body, fn_used_top, &u);
        if (!u.used) continue;
        f = stmt_proc_def(STMT_FUNC_DEF, s->def_fn.name, s->line);
        b = stmt_assign(s->def_fn.name, var_type_from_name(s->def_fn.name), s->def_fn.body, s->line);
        if (!f || !b) { free(f); free(b); return 0; }
        f->proc_def.is_def_fn = 1;
        f->proc_def.return_type = var_type_from_name(s->def_fn.name);
        for (int i = 0; i < s->def_fn.nparams; i++)
            stmt_proc_add_param(f, s->def_fn.params[i], s->def_fn.param_types[i]);
        stmt_proc_set_body(f, b);
        s->def_fn.body = NULL;
        f->next = s->next;
        f->unsep = s->unsep;
        s->next = NULL;
        stmt_free(s);
        *at = f;
        again = 1;
    }
    return again;
}

/* what a DEF FN says that the main program takes as its own, said there,
 * before it: its DIMs -- all but a DIM with bounds to work
 * out, which runs where it stands (QBasic: again is Duplicate definition) */
static void def_fn_hoist(stmt_t **prog) {
    for (stmt_t **at = prog; *at; at = &(*at)->next) {
        stmt_t *def = *at, *hoisted = NULL, **h = &hoisted;
        if (def->type != STMT_FUNC_DEF || !def->proc_def.is_def_fn) continue;
        for (stmt_t **b = &def->proc_def.body; *b; ) {
            stmt_t *s = *b;
            char a[68];
            int out = 0;
            if (s->type == STMT_DIM && !s->dim_stmt.is_redim && s->dim_stmt.const_bounds) {
                snprintf(a, sizeof a, "%s()", s->dim_stmt.name);
                out = !is_own_name(def, a);
                for (const stmt_t *c = def->proc_def.body; c; c = c->next)
                    if (c->type == STMT_CONST && !s->dim_stmt.is_static) out = 0;  /* (its bound may be one) */
            }
            if (s->type == STMT_DIM_SCALAR) out = !is_own_name(def, s->dim_scalar.name);
            if (s->type == STMT_DIM_AS_TYPE) out = !is_own_name(def, s->dim_as_type.name);
            if (!out) { b = &s->next; continue; }
            *b = s->next;
            *h = s;
            h = &s->next;
        }
        if (!hoisted) continue;
        *h = def;
        *at = hoisted;
        at = h;
    }
}

/* Take the statements of *at that want() says, its blocks' too, to *tail */
static void take_stmts(stmt_t **at, stmt_t ***tail, int (*want)(stmt_t *, void *), void *ctx) {
    while (*at) {
        stmt_t *s = *at;
        switch (s->type) {
        case STMT_IF:
            take_stmts(&s->if_stmt.then_body, tail, want, ctx);
            take_stmts(&s->if_stmt.else_body, tail, want, ctx);
            break;
        case STMT_FOR: take_stmts(&s->for_stmt.body, tail, want, ctx); break;
        case STMT_WHILE: take_stmts(&s->while_stmt.body, tail, want, ctx); break;
        case STMT_DO_LOOP: take_stmts(&s->do_loop.body, tail, want, ctx); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) take_stmts(&c->body, tail, want, ctx);
            break;
        default: break;
        }
        if (want(s, ctx)) {
            if (s->type == STMT_LABEL) {        /* (its DATA's label stays a label here too) */
                char name[64];
                snprintf(name, sizeof name, "%.62s@", s->label.name);
                stmt_t *l = stmt_label(name, s->line);
                if (l) { **tail = l; *tail = &l->next; }
            } else {
                *at = s->next;
                s->next = NULL;
                **tail = s;
                *tail = &s->next;
                continue;
            }
        }
        at = &s->next;
    }
}

/* --- a procedure's DATA is the program's, in the text's order (QBasic):
 * said before the procedure, in the main program; and a label of a
 * procedure's that a RESTORE names -- one anywhere, no label of the main
 * program's -- there too, as NAME@, which the RESTORE then names --- */

typedef struct { const char *name; int found; } label_is_t;

static void label_is(stmt_t *s, void *ctx) {
    label_is_t *l = ctx;
    if (s->type == STMT_LABEL && strcmp(s->label.name, l->name) == 0) l->found = 1;
}

static void restore_name(stmt_t *s, void *ctx) {
    label_is_t l = { s->restore_stmt.label, 0 };
    stmt_t *prog = ctx;
    if (s->type != STMT_RESTORE || !l.name[0]) return;
    stmts_walk(prog, label_is, &l);
    if (l.found) return;
    for (stmt_t *d = prog; d && !l.found; d = d->next)
        if (d->type == STMT_SUB_DEF || d->type == STMT_FUNC_DEF) stmts_walk(d->proc_def.body, label_is, &l);
    if (l.found) {
        size_t n = strlen(s->restore_stmt.label);
        if (n > 62) n = 62;
        s->restore_stmt.label[n] = '@';
        s->restore_stmt.label[n + 1] = '\0';
    }
}

static void restores_label(stmt_t *s, void *ctx) {
    label_is_t *l = ctx;
    size_t n = strlen(l->name);
    if (s->type == STMT_RESTORE && strncmp(s->restore_stmt.label, l->name, n) == 0 &&
        strcmp(s->restore_stmt.label + n, "@") == 0) l->found = 1;
}

static int data_wanted(stmt_t *s, void *ctx) {
    if (s->type == STMT_LABEL) {
        label_is_t l = { s->label.name, 0 };
        stmts_walk(ctx, restores_label, &l);
        for (stmt_t *d = ctx; d && !l.found; d = d->next)
            if (d->type == STMT_SUB_DEF || d->type == STMT_FUNC_DEF) stmts_walk(d->proc_def.body, restores_label, &l);
        return l.found;
    }
    return s->type == STMT_DATA;
}

static void is_data(stmt_t *s, void *ctx) { if (s->type == STMT_DATA) *(int *)ctx = 1; }

static void data_hoist(stmt_t **prog) {
    int any = 0;
    for (stmt_t *s = *prog; s && !any; s = s->next)
        if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) stmts_walk(s->proc_def.body, is_data, &any);
    if (!any) return;
    stmts_walk(*prog, restore_name, *prog);
    for (stmt_t *s = *prog; s; s = s->next)
        if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) stmts_walk(s->proc_def.body, restore_name, *prog);
    for (stmt_t **at = prog; *at; at = &(*at)->next) {
        stmt_t *def = *at, *head = NULL, **tail = &head;
        if (def->type != STMT_SUB_DEF && def->type != STMT_FUNC_DEF) continue;
        take_stmts(&def->proc_def.body, &tail, data_wanted, *prog);
        if (!head) continue;
        *tail = def;
        *at = head;
        at = tail;
    }
}

/* SHARED and STATIC in a block of a procedure's are its own all the same
 * (QBasic): said before the block */
static int is_list(stmt_t *s, void *ctx) {
    (void)ctx;
    return s->type == STMT_SHARED || s->type == STMT_STATIC;
}

static void list_hoist(stmt_t *prog) {
    for (stmt_t *d = prog; d; d = d->next) {
        if (d->type != STMT_SUB_DEF && d->type != STMT_FUNC_DEF) continue;
        for (stmt_t **at = &d->proc_def.body; *at; at = &(*at)->next) {
            stmt_t *s = *at, *rest = s->next, *head = NULL, **tail = &head;
            if (is_list(s, NULL)) continue;
            s->next = NULL;
            take_stmts(&s, &tail, is_list, NULL);
            s->next = rest;
            if (!head) continue;
            *tail = s;
            *at = head;
            at = tail;
        }
    }
}

/* --- a FUNCTION's name in an expression of its own is the FUNCTION
 * (QBasic): called again, with no arguments, not its value so far --- */

static void self_expr(expr_t *e, void *ctx) {
    const stmt_t *def = ctx;
    char bare[64];
    if (e->type != EXPR_VARIABLE) return;
    if (strcmp(e->var.name, def->proc_def.name) != 0 &&
        !(ast_name_bare(def->proc_def.name, bare) && strcmp(bare, e->var.name) == 0)) return;
    e->type = EXPR_CALL;                        /* (as expr_call makes one) */
    e->paren = 1;                               /* (no () written: the checker's) */
    memset(&e->call, 0, sizeof e->call);
    ast_name_copy(e->call.name, def->proc_def.name);
}
static void self_top(expr_t *e, void *ctx) { expr_walk(e, self_expr, ctx); }

static void self_stmt(stmt_t *s, void *ctx) {
    if (s->type == STMT_SWAP) {                 /* (its value set: SWAP f, x) */
        if (s->swap_stmt.lhs->type != EXPR_VARIABLE) self_top(s->swap_stmt.lhs, ctx);
        if (s->swap_stmt.rhs->type != EXPR_VARIABLE) self_top(s->swap_stmt.rhs, ctx);
    } else
        stmt_exprs(s, self_top, ctx);
}

static void self_calls(stmt_t *prog) {
    for (stmt_t *s = prog; s; s = s->next)
        if (s->type == STMT_FUNC_DEF && !s->proc_def.is_def_fn) stmts_walk(s->proc_def.body, self_stmt, s);
}

static void static_procs(stmt_t **progp) {
    while (def_fn_spread(progp)) ;
    data_hoist(progp);
    list_hoist(*progp);
    self_calls(*progp);
    def_fn_hoist(progp);
    stmt_t *prog = *progp;
    for (stmt_t *s = prog; s; s = s->next) {
        if ((s->type != STMT_SUB_DEF && s->type != STMT_FUNC_DEF) ||
            !(s->proc_def.is_static || s->proc_def.is_def_fn)) continue;
        statics_t st = { prog, s, NULL, NULL, statics_add, s->proc_def.is_def_fn, NULL };
        statics_walk(&st, s->proc_def.body);
        if (st.list) {
            stmt_t *l = st.list;
            while (l->next) l = l->next;
            l->next = s->proc_def.body;
            s->proc_def.body = st.list;
        }
    }
}

/* --- a CONST is so wherever it stands, in a block that never runs or
 * past a GOTO (QBasic reads it, nothing runs): those whose values are
 * known go to the head of their program or procedure --- */

static void const_take(stmt_t **at, stmt_t ***tail) {
    while (*at) {
        stmt_t *s = *at;
        switch (s->type) {
        case STMT_IF: const_take(&s->if_stmt.then_body, tail); const_take(&s->if_stmt.else_body, tail); break;
        case STMT_FOR: const_take(&s->for_stmt.body, tail); break;
        case STMT_WHILE: const_take(&s->while_stmt.body, tail); break;
        case STMT_DO_LOOP: const_take(&s->do_loop.body, tail); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) const_take(&c->body, tail);
            break;
        case STMT_CONST:
            if (s->const_stmt.value->type != EXPR_LITERAL) break;
            *at = s->next;
            s->next = NULL;
            **tail = s;
            *tail = &s->next;
            continue;
        default: break;
        }
        at = &s->next;
    }
}

static void const_hoist(stmt_t **prog) {
    stmt_t *head = NULL, **tail = &head;
    const_take(prog, &tail);
    *tail = *prog;
    *prog = head;
    for (stmt_t *s = *prog; s; s = s->next)
        if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) const_hoist(&s->proc_def.body);
}

stmt_t *parser_parse(parser_t *p) {
    stmt_t *head = NULL;
    stmt_t *tail = NULL;
    if (p->has_func) funcs_note(p);
    while (!lexer_check(&p->lex, TOK_EOF) && p->error == ERR_NONE) {
        skip_eol(p);
        if (lexer_check(&p->lex, TOK_EOF)) break;
        if (lexer_check(&p->lex, TOK_COLON)) {
            lexer_skip(&p->lex);
            continue;
        }
        stmt_t *s = parse_stmt(p);
        if (!s) {
            if (p->error != ERR_NONE) { stmt_free(head); return NULL; }
            continue;
        }
        stmt_append(&head, &tail, s);
    }
    if (lexer_error(p)) { stmt_free(head); return NULL; }
    if (p->explicit_names && p->error == ERR_NONE) explicit_check(p, head);
    if (p->error != ERR_NONE) { stmt_free(head); return NULL; }
    const_hoist(&head);
    static_procs(&head);
    if (p->wide_calls) wide_check(p, head);
    free(parser_notes);
    parser_notes = p->lex.notes;
    parser_nnotes = p->lex.nnotes;
    p->lex.notes = NULL;
    return head;
}

/* the statements of one typed line, colons between them, chained (a
 * FOR and its NEXT can share the line) */
stmt_t *parser_parse_line(parser_t *p) {
    stmt_t *head = NULL, *tail = NULL;
    skip_eol(p);
    while (!lexer_check(&p->lex, TOK_EOF) && !lexer_check(&p->lex, TOK_EOL)) {
        stmt_t *s = parse_stmt(p);
        if (p->error != ERR_NONE) { stmt_free(s); stmt_free(head); return NULL; }
        if (s) stmt_append(&head, &tail, s);
        if (!lexer_match(&p->lex, TOK_COLON)) break;
    }
    if (lexer_error(p)) { stmt_free(head); return NULL; }
    return head;
}

int parser_had_error(parser_t *p) {
    return p->error != ERR_NONE;
}
