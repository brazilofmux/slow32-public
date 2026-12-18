#include <stdio.h>
#include <string.h>
#include <strings.h>
#include <stdlib.h>
#include <ctype.h>
#include "lex.h"
#include "util.h"
#include "date.h"
#include "gc.h"

void lexer_init(lexer_t *l, const char *input) {
    lexer_init_ext(l, input, NULL);
}

void lexer_init_ext(lexer_t *l, const char *input, memvar_store_t *store) {
    /* Not memset(l, 0, sizeof *l): the struct is 2.4KB, most of it the macro
     * stack, which is only read below macro_depth; a lexer is initialised for
     * every statement and most sub-clauses. */
    memset(&l->current, 0, sizeof(l->current));
    l->token_start = NULL;
    l->token_src = NULL;
    l->macro_src = NULL;
    l->prev_type = (token_type_t)0;
    l->macro_depth = 0;
    l->input = input;
    l->p = input;
    l->store = store;
    l->error = NULL;
    lex_next(l); /* prime the first token */
}

/* Internal helper: get next char, handling macro expansion stack */
static char lex_get_char(lexer_t *l);
static char lex_peek_char(lexer_t *l);
static void lex_unget_char(lexer_t *l, char c);
static int lex_push_macro(lexer_t *l, const char *text);
static void macro_expand_into(const char *src, memvar_store_t *store,
                              char *dst, int size, int depth);

void lex_expand_macros(const char *src, memvar_store_t *store, char *dst, int size) {
    macro_expand_into(src, store, dst, size, 0);
}

const char *lex_src(const lexer_t *l) {
    return l->token_src ? l->token_src : l->token_start ? l->token_start : "";
}

void lex_get_remaining(lexer_t *l, char *out_buf, int size) {
    /* from the input itself: a token read out of a macro has the rest of
     * the line after the macro, not just the rest of its expansion (CREATE
     * &filename FROM ddbbuuuu.ext lost its FROM) */
    const char *start = l->token_src ? l->token_src : l->token_start ? l->token_start : "";
    if (l->store) {
        macro_expand_into(start, l->store, out_buf, size, 0);
    } else {
        str_copy(out_buf, start, size);
    }
    l->current.type = TOK_EOF;
}

static char lex_get_char(lexer_t *l) {
    for (;;) {
        char c;

        while (l->macro_depth > 0) {
            c = *l->macro_stack[l->macro_depth - 1].p;
            if (c != '\0') {
                l->macro_stack[l->macro_depth - 1].p++;
                break;
            }
            /* End of current macro level */
            l->macro_depth--;
        }
        if (l->macro_depth == 0) {
            c = *l->p;
            if (c != '\0') l->p++;
        }

        if (c == '\0') return '\0';

        /* Macro expansion: &name -> memvar string (supports nesting) */
        if (c == '&' && l->store && lex_peek_char(l) != '&') {
            char name[MEMVAR_NAMELEN];
            value_t val;
            int ni = 0;
            char n = lex_peek_char(l);
            int depth0;
            const char *name_at;

            if (!is_ident_start(n)) {
                return c;
            }
            if (l->macro_depth == 0) l->macro_src = l->p - 1;
            depth0 = l->macro_depth;
            name_at = depth0 > 0 ? l->macro_stack[depth0 - 1].p : l->p;

            while (is_ident_char(n = lex_get_char(l)) && ni < MEMVAR_NAMELEN - 1) {
                name[ni++] = n;
            }
            name[ni] = '\0';

            if (n != '.') {
                lex_unget_char(l, n);
            }

            if (memvar_find(l->store, name, &val) == 0 && val.type == VAL_CHAR) {
                if (lex_push_macro(l, val_text(&val)) < 0) {
                    l->error = "Macro nesting overflow";
                    return '\0';
                }
                continue; /* pull from expanded macro */
            }
            /* Not a string variable: the text stays as written, "&nosuch"
             * (dBASE III), and the name is read as itself after the & */
            if (l->macro_depth == depth0) {
                if (depth0 > 0) l->macro_stack[depth0 - 1].p = name_at;
                else l->p = name_at;
                return c;
            }
            continue;
        }

        return c;
    }
}

/* Internal helper: peek next char without consuming */
static char lex_peek_char(lexer_t *l) {
    if (l->macro_depth > 0) {
        return *l->macro_stack[l->macro_depth - 1].p;
    }
    return *l->p;
}

/* Internal helper: "unget" char (only works within current level) */
static void lex_unget_char(lexer_t *l, char c) {
    if (c == '\0') return;
    if (l->macro_depth > 0) {
        if (l->macro_stack[l->macro_depth - 1].p > l->macro_stack[l->macro_depth - 1].buf)
            l->macro_stack[l->macro_depth - 1].p--;
    } else {
        if (l->p > l->input) l->p--;
    }
}

static int lex_push_macro(lexer_t *l, const char *text) {
    if (!text || text[0] == '\0') return 0;
    if (l->macro_depth >= MAX_MACRO_NESTING) return -1;
    str_copy(l->macro_stack[l->macro_depth].buf, text,
             sizeof(l->macro_stack[l->macro_depth].buf));
    l->macro_stack[l->macro_depth].p = l->macro_stack[l->macro_depth].buf;
    l->macro_depth++;
    return 0;
}

static void macro_expand_into(const char *src, memvar_store_t *store,
                              char *dst, int size, int depth) {
    const char *s = src;
    char *d = dst;
    char *end = dst + size - 1;

    if (!store || depth >= MAX_MACRO_NESTING) {
        str_copy(dst, src, size);
        return;
    }

    while (*s && d < end) {
        if (*s == '&' && s[1] != '&' && is_ident_start(s[1])) {
            char name[MEMVAR_NAMELEN];
            value_t val;
            int i = 0;
            s++; /* skip & */
            while (is_ident_char(*s) && i < MEMVAR_NAMELEN - 1)
                name[i++] = *s++;
            name[i] = '\0';
            if (*s == '.') s++; /* optional delimiter */

            if (memvar_find(store, name, &val) == 0 && val.type == VAL_CHAR) {
                char expanded[256];
                macro_expand_into(val_text(&val), store, expanded, sizeof(expanded), depth + 1);
                {
                    int len = strlen(expanded);
                    if (d + len > end) len = (int)(end - d);
                    memcpy(d, expanded, len);
                    d += len;
                }
            }
            else {   /* not a string variable: as written (dBASE III) */
                const char *from = s - 1;
                while (from > src && *from != '&') from--;
                while (from < s && d < end) *d++ = *from++;
            }
            continue;
        }
        *d++ = *s++;
    }
    *d = '\0';
}

/* The text with its macros expanded, for a statement that begins with one */
void lex_macro_expand(const char *src, memvar_store_t *store, char *out, int size) {
    macro_expand_into(src, store, out, size, 0);
}
/* The text of a string literal up to its closing quote (the input's end
 * if none): text takes the first 255 bytes, long_str the whole when it
 * is longer */
static void lex_string_body(lexer_t *l, token_t *t, char quote) {
    char c, *big = NULL;
    int i = 0, cap = 0;
    while ((c = lex_get_char(l)) != '\0' && c != quote) {
        if (i < (int)sizeof(t->text) - 1) t->text[i] = c;
        else {
            if (i >= cap) {
                char *g;
                cap = cap ? cap * 2 : 1024;
                g = realloc(big, (size_t)cap + 1);
                if (!g) break;
                if (!big) memcpy(g, t->text, (size_t)i);
                big = g;
            }
            big[i] = c;
        }
        i++;
    }
    if (big) {
        big[i] = '\0';
        gc_register(big, GC_TEXT, (size_t)cap + 1);   /* a token may be copied, and outlive this one */
        t->long_str = big;
        t->long_len = i;
    }
    if (i > (int)sizeof(t->text) - 1) i = (int)sizeof(t->text) - 1;
    t->text[i] = '\0';
    t->type = TOK_STRING;
    t->unterminated = c != quote;
}

value_t lex_string_value(const token_t *t) {
    return t->long_str ? val_strn(t->long_str, t->long_len) : val_str(t->text);
}

token_type_t lex_next(lexer_t *l) {
    char c;
    token_t *t = &l->current;
    token_type_t prev = t->type;
    l->prev_type = prev;
    t->long_str = NULL;   /* the last literal's: the collector's now */

    /* Skip whitespace */
    for (;;) {
        c = lex_get_char(l);
        if (c == '\0') {
            l->token_start = l->p;
            l->token_src = l->p;
            t->type = TOK_EOF;
            t->text[0] = '\0';
            return t->type;
        }
        if (c != ' ' && c != '\t' && c != '\r' && c != '\n') break;
    }

    /* NOTE: When inside a macro expansion, token_start points into the macro
       stack buffer, not the original input.  Callers that capture token_start
       (e.g., FOR/WHILE condition strings) must memcpy immediately before the
       lexer advances or the stack is reused. */
    l->token_start = (l->macro_depth > 0) ? l->macro_stack[l->macro_depth - 1].p - 1 : l->p - 1;
    l->token_src = (l->macro_depth > 0) ? l->macro_src : l->p - 1;
    t->from_macro = l->macro_depth > 0;

    t->text[0] = c;
    t->text[1] = '\0';

    /* Identifiers and potential Keywords */
    if (is_ident_start(c)) {
        int i = 0;
        t->text[i++] = c;
        while (is_ident_char(c = lex_get_char(l)) && i < (int)sizeof(t->text) - 1) {
            t->text[i++] = c;
        }
        t->text[i] = '\0';
        lex_unget_char(l, c);
        t->type = TOK_IDENT;
        return t->type;
    }

    /* Numbers */
    if (isdigit((unsigned char)c) || (c == '.' && isdigit((unsigned char)lex_peek_char(l)))) {
        int i = 0;
        t->text[i++] = c;
        while ((isdigit((unsigned char)(c = lex_get_char(l))) || c == '.') && i < (int)sizeof(t->text) - 1) {
            /* 22.AND. is the number 22 and an operator (Harbour reads it so;
             * a joined continuation can write it) */
            if (c == '.' && l->macro_depth == 0 &&
                (strncasecmp(l->p, "AND.", 4) == 0 || strncasecmp(l->p, "OR.", 3) == 0 ||
                 strncasecmp(l->p, "NOT.", 4) == 0 || strncasecmp(l->p, "T.", 2) == 0 ||
                 strncasecmp(l->p, "F.", 2) == 0 || strncasecmp(l->p, "Y.", 2) == 0 ||
                 strncasecmp(l->p, "N.", 2) == 0))
                break;
            t->text[i++] = c;
        }
        /* an exponent, 1E+2 or 3e-1 (dBASE III reads them so; they read
         * as 1 and dropped the rest of the line) */
        if ((c == 'e' || c == 'E') && l->macro_depth == 0 &&
            (isdigit((unsigned char)l->p[0]) ||
             ((l->p[0] == '+' || l->p[0] == '-') && isdigit((unsigned char)l->p[1]))) &&
            i < (int)sizeof(t->text) - 4) {
            t->text[i++] = c;
            c = lex_get_char(l);
            t->text[i++] = c;
            while (isdigit((unsigned char)(c = lex_get_char(l))) && i < (int)sizeof(t->text) - 1)
                t->text[i++] = c;
        }
        t->text[i] = '\0';
        lex_unget_char(l, c);
        t->num_val = atof(t->text);
        t->type = TOK_NUMBER;
        return t->type;
    }

    /* String literals */
    if (c == '"' || c == '\'') {
        lex_string_body(l, t, c);
        return t->type;
    }

    /* Logical literals or Dot Keywords */
    if (c == '.') {
        char buf[32];
        int i = 0;
        while (is_ident_char(c = lex_get_char(l)) && i < (int)sizeof(buf) - 1) {
            buf[i++] = c;
        }
        buf[i] = '\0';
        if (c == '.') {
            if (str_icmp(buf, "AND") == 0) { t->type = TOK_AND; return t->type; }
            if (str_icmp(buf, "OR") == 0) { t->type = TOK_OR; return t->type; }
            if (str_icmp(buf, "NOT") == 0) { t->type = TOK_NOT; return t->type; }
            if (str_icmp(buf, "T") == 0) { t->type = TOK_LOGIC; t->logic_val = 1; return t->type; }
            if (str_icmp(buf, "F") == 0) { t->type = TOK_LOGIC; t->logic_val = 0; return t->type; }
            /* .Y. and .N.: dBASE III's other spelling of .T. and .F. */
            if (str_icmp(buf, "Y") == 0) { t->type = TOK_LOGIC; t->logic_val = 1; return t->type; }
            if (str_icmp(buf, "N") == 0) { t->type = TOK_LOGIC; t->logic_val = 0; return t->type; }
        }
        /* Backtrack if not a dot keyword */
        while (i > 0) lex_unget_char(l, buf[--i]);
        lex_unget_char(l, c);
        c = '.'; /* restore c */
    }

    /* Date literals {MM/DD/YY} */
    if (c == '{') {
        char buf[64];
        int i = 0;
        while ((c = lex_get_char(l)) != '\0' && c != '}' && i < (int)sizeof(buf) - 1) {
            buf[i++] = c;
        }
        if (c == '}') {
            /* {MM/DD/YY} only when it is date-shaped: digits and
             * separators; anything else is Clipper's { (an array, a
             * code block) */
            int k, digits = 0, seps = 0, other = 0;
            char sep = 0;
            buf[i] = '\0';
            for (k = 0; k < i; k++) {
                if (buf[k] >= '0' && buf[k] <= '9') digits++;
                else if (buf[k] == '/' || buf[k] == '-' || buf[k] == '.') {
                    if (sep && buf[k] != sep) other++;
                    sep = buf[k];
                    seps++;
                }
                else if (buf[k] != ' ') other++;
            }
            /* two like separators, as 10/29/26: {1.5} and {} are arrays */
            if (seps == 2 && !other) {   /* {  /  /  } too: the blank date */
                t->date_val = date_from_mdy(buf);
                t->type = TOK_DATE;
                return t->type;
            }
        }
        /* not a date literal: give the text back, { is a brace */
        if (c != '\0') lex_unget_char(l, c);
        while (i > 0) lex_unget_char(l, buf[--i]);
        t->type = TOK_LBRACE;
        return t->type;
    }

    /* Multi-character operators */
    char next = lex_get_char(l);
    if (c == '<' && next == '>') { t->type = TOK_NE; return t->type; }
    if (c == '<' && next == '=') { t->type = TOK_LE; return t->type; }
    if (c == '>' && next == '=') { t->type = TOK_GE; return t->type; }
    if (c == '-' && next == '>') { t->type = TOK_ARROW; return t->type; }
    if (c == '*' && next == '*') { t->type = TOK_POWER; return t->type; }
    if (c == '=' && next == '=') { t->type = TOK_EXACT_EQ; return t->type; }
    /* Clipper 5 */
    if (c == '!' && next == '=') { t->type = TOK_NE; return t->type; }
    if (c == ':' && next == '=') { t->type = TOK_ASSIGN; return t->type; }
    if (c == '+' && next == '=') { t->type = TOK_ADDEQ; return t->type; }
    if (c == '-' && next == '=') { t->type = TOK_SUBEQ; return t->type; }
    if (c == '*' && next == '=') { t->type = TOK_MULEQ; return t->type; }
    if (c == '/' && next == '=') { t->type = TOK_DIVEQ; return t->type; }
    if (c == '%' && next == '=') { t->type = TOK_MODEQ; return t->type; }
    if (c == '^' && next == '=') { t->type = TOK_POWEQ; return t->type; }
    if (c == '+' && next == '+') { t->type = TOK_INC; return t->type; }
    if (c == '-' && next == '-') { t->type = TOK_DEC; return t->type; }
    lex_unget_char(l, next);

    /* Single character operators */
    switch (c) {
        case '+': t->type = TOK_PLUS; break;
        case '-': t->type = TOK_MINUS; break;
        case '*': t->type = TOK_MUL; break;
        case '/': t->type = TOK_DIV; break;
        case '(': t->type = TOK_LPAREN; break;
        case ')': t->type = TOK_RPAREN; break;
        case '[':
            /* After identifier/rparen/rbracket: array index. Otherwise: string literal. */
            if (prev == TOK_IDENT || prev == TOK_RPAREN || prev == TOK_RBRACKET || prev == TOK_RBRACE) {
                t->type = TOK_LBRACKET;
            } else {
                lex_string_body(l, t, ']');
            }
            break;
        case ']': t->type = TOK_RBRACKET; break;
        case ',': t->type = TOK_COMMA; break;
        case '=': t->type = TOK_EQ; break;
        case '<': t->type = TOK_LT; break;
        case '>': t->type = TOK_GT; break;
        case '#': t->type = TOK_NE; break;
        case '$': t->type = TOK_SUBSTR; break;
        case '%': t->type = TOK_MOD; break;
        case '}': t->type = TOK_RBRACE; break;
        case '|': t->type = TOK_PIPE; break;
        case '@': t->type = TOK_AT; break;
        case ':': t->type = TOK_COLON; break;
        case '&': t->type = TOK_MACRO; break;
        case '^': t->type = TOK_POWER; break;
        case '!': t->type = TOK_NOT; break;
        case '.': t->type = TOK_DOT; break;
        default:
            t->type = TOK_ERROR;
            l->error = "Unexpected character";
            break;
    }
    
    return t->type;
}

token_type_t lex_peek(lexer_t *l) {
    return l->current.type;
}

int is_keyword(const char *ident, const char *kw) {
    int ident_len;
    /* keywords are upper-case; most calls fail on the first letter */
    {
        char c = ident[0];
        if (c >= 'a' && c <= 'z') c -= 32;
        if (c != kw[0]) return 0;
    }
    ident_len = strlen(ident);
    int kw_len = strlen(kw);
    int min_len = (kw_len < 4) ? kw_len : 4;
    if (ident_len < min_len) return 0;
    if (ident_len > kw_len) return 0;
    return str_nicmp(ident, kw, ident_len) == 0;
}

int lex_is_reserved(const char *ident) {
    static const char *reserved[] = {
        "PROCEDURE", "FUNCTION", "IF", "ELSE", "ENDIF",
        "DO", "WHILE", "ENDDO", "FOR", "NEXT", "RETURN",
        "PARAMETERS", "PRIVATE", "PUBLIC", "CASE", "OTHERWISE",
        "ENDCASE", "LOOP", "EXIT", "QUIT", "CANCEL", NULL
    };
    int i;
    for (i = 0; reserved[i]; i++) {
        if (is_keyword(ident, reserved[i])) return 1;
    }
    return 0;
}
