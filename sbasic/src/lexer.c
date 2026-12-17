#include "lexer.h"
#include "error.h"
#include <stdio.h>
#include <string.h>
#include <strings.h>
#include <stdlib.h>
#include <ctype.h>

/* ASCII classes, inline: the C locale's, without a call for every
 * character of the program (and safe for a negative char) */
static inline int lx_isdigit(int c) { return c >= '0' && c <= '9'; }
static inline int lx_isalpha(int c) { return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z'); }
static inline int lx_isalnum(int c) { return lx_isdigit(c) || lx_isalpha(c); }
static inline int lx_isxdigit(int c) { return lx_isdigit(c) || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f'); }
static inline int lx_toupper(int c) { return c >= 'a' && c <= 'z' ? c - 32 : c; }

/* Keyword table: uppercase name -> token type */
typedef struct {
    const char *name;
    token_type_t type;
} keyword_t;

static const keyword_t keywords[] = {
    { "PRINT",  TOK_PRINT },
    { "INPUT",  TOK_INPUT },
    { "LET",    TOK_LET },
    { "CLS",    TOK_CLS },
    { "LOCATE", TOK_LOCATE },
    { "COLOR",  TOK_COLOR },
    { "IF",     TOK_IF },
    { "THEN",   TOK_THEN },
    { "ELSE",   TOK_ELSE },
    { "END",    TOK_END },
    { "FOR",    TOK_FOR },
    { "TO",     TOK_TO },
    { "STEP",   TOK_STEP },
    { "NEXT",   TOK_NEXT },
    { "WHILE",  TOK_WHILE },
    { "WEND",   TOK_WEND },
    { "AND",    TOK_AND },
    { "OR",     TOK_OR },
    { "NOT",    TOK_NOT },
    { "MOD",    TOK_MOD },
    { "REM",    TOK_REM },
    { "DIM",    TOK_DIM },
    { "SUB",    TOK_SUB },
    { "FUNCTION", TOK_FUNCTION },
    { "CALL",   TOK_CALL },
    { "GOTO",   TOK_GOTO },
    { "GOSUB",  TOK_GOSUB },
    { "RETURN", TOK_RETURN },
    { "DO",     TOK_DO },
    { "LOOP",   TOK_LOOP },
    { "UNTIL",  TOK_UNTIL },
    { "SELECT", TOK_SELECT },
    { "CASE",   TOK_CASE },
    { "EXIT",   TOK_EXIT },
    { "CONST",  TOK_CONST },
    { "SHARED", TOK_SHARED },
    { "DECLARE", TOK_DECLARE },
    { "AS",     TOK_AS },
    { "IS",     TOK_IS },
    { "DATA",   TOK_DATA },
    { "READ",   TOK_READ },
    { "RESTORE", TOK_RESTORE },
    { "ERASE",  TOK_ERASE },
    { "REDIM",  TOK_REDIM },
    { "SWAP",   TOK_SWAP },
    { "RANDOMIZE", TOK_RANDOMIZE },
    { "USING",  TOK_USING },
    { "SLEEP",  TOK_SLEEP },
    { "OPEN",   TOK_OPEN },
    { "CLOSE",  TOK_CLOSE },
    { "LINE",   TOK_LINE },
    { "WRITE",  TOK_WRITE },
    { "KILL",   TOK_KILL },
    { "NAME",   TOK_NAME },
    { "APPEND", TOK_APPEND },
    { "OUTPUT", TOK_OUTPUT },
    { "BINARY", TOK_BINARY },
    { "RANDOM", TOK_RANDOM },
    { "GET",    TOK_GET },
    { "PUT",    TOK_PUT },
    { "SEEK",   TOK_SEEK },
    { "TYPE",   TOK_TYPE },
    { "STATIC", TOK_STATIC },
    { "ON",     TOK_ON },
    { "ERROR",  TOK_ERROR },
    { "RESUME", TOK_RESUME },
    { "DEFINT", TOK_DEFINT },
    { "DEFLNG", TOK_DEFLNG },
    { "DEFDBL", TOK_DEFDBL },
    { "DEFSTR", TOK_DEFSTR },
    { "DEFSNG", TOK_DEFSNG },
    { "BEEP",   TOK_BEEP },
    { "TRACE",  TOK_TRACE },
    { "SPLIT",  TOK_SPLIT },
    { "XOR",    TOK_XOR },
    { "IMP",    TOK_IMP },
    { "EQV",    TOK_EQV },
    { "ELSEIF", TOK_ELSEIF },
    { "DEF",    TOK_DEF },
    { "SHELL",  TOK_SHELL },
    { "CHDIR",  TOK_CHDIR },
    { "MKDIR",  TOK_MKDIR },
    { "RMDIR",  TOK_RMDIR },
    { "LPRINT", TOK_LPRINT },
    { "POKE",   TOK_POKE },
    { "SCREEN", TOK_SCREEN },
    { "FIELD",  TOK_FIELD },
    { "LSET",   TOK_LSET },
    { "RSET",   TOK_RSET },
    { "WIDTH",  TOK_WIDTH },
    { "CHAIN",  TOK_CHAIN },
    { "PCOPY",  TOK_PCOPY },
    { "KEY",    TOK_KEY },
    { "SOUND",  TOK_SOUND },
    { "PLAY",   TOK_PLAY },
    { "CLEAR",  TOK_CLEAR },
    { "ENVIRON", TOK_ENVIRON },
    { "VIEW",   TOK_VIEW },
    { "PALETTE", TOK_PALETTE },
    { "WAIT",   TOK_WAIT },
    { "OUT",    TOK_OUT },
    { "COMMON", TOK_COMMON },
    { "PSET",   TOK_PSET },
    { "PRESET", TOK_PRESET },
    { "CIRCLE", TOK_CIRCLE },
    { "PAINT",  TOK_PAINT },
    { "DRAW",   TOK_DRAW },
    { "RUN",    TOK_RUN },
    /* (LIST, NEW, LOAD, SAVE, BYE: the REPL's, read as its text -- a
     * program may name a SUB so) */
    { NULL, 0 }
};

/* The words QBasic keeps (each tried there as a name), in two kinds: one
 * kept alone or with %, &, ! or #, and one kept with $ */
static const char *const kept[] = {
    "ABS", "ACCESS", "ALIAS", "AND", "ANY", "APPEND", "AS", "ASC", "ATN", "BASE", "BEEP",
    "BINARY", "BLOAD", "BSAVE", "BYVAL", "CALL", "CALLS", "CASE", "CDBL", "CDECL", "CHAIN",
    "CHDIR", "CINT", "CIRCLE", "CLEAR", "CLNG", "CLOSE", "CLS", "COLOR", "COM", "COMMON",
    "CONST", "COS", "CSNG", "CSRLIN", "CVD", "CVDMBF", "CVI", "CVL", "CVS", "CVSMBF", "DECLARE",
    "DEF", "DEFDBL", "DEFINT", "DEFLNG", "DEFSNG", "DEFSTR", "DIM", "DO", "DOUBLE", "DRAW",
    "ELSE", "ELSEIF", "END", "ENDIF", "ENVIRON", "EOF", "EQV", "ERASE", "ERDEV", "ERL", "ERR",
    "ERROR", "EXIT", "EXP", "FIELD", "FILEATTR", "FILES", "FIX", "FN", "FOR", "FRE", "FREEFILE",
    "FUNCTION", "GET", "GOSUB", "GOTO", "IF", "IMP", "INP", "INPUT", "INSTR", "INT", "INTEGER",
    "IOCTL", "IS", "KEY", "KILL", "LBOUND", "LEN", "LET", "LINE", "LIST", "LOC", "LOCAL",
    "LOCATE", "LOCK", "LOF", "LOG", "LONG", "LOOP", "LPOS", "LPRINT", "LSET", "MKDIR", "MOD",
    "NAME", "NEXT", "NOT", "OFF", "ON", "OPEN", "OPTION", "OR", "OUT", "OUTPUT", "PAINT",
    "PALETTE", "PCOPY", "PEEK", "PEN", "PLAY", "PMAP", "POINT", "POKE", "POS", "PRESET",
    "PRINT", "PSET", "PUT", "RANDOM", "RANDOMIZE", "READ", "REDIM", "REM", "RESET", "RESTORE",
    "RESUME", "RETURN", "RMDIR", "RND", "RSET", "RUN", "SADD", "SCREEN", "SEEK", "SEG",
    "SELECT", "SETMEM", "SGN", "SHARED", "SHELL", "SIGNAL", "SIN", "SINGLE", "SLEEP", "SOUND",
    "SPC", "SQR", "STATIC", "STEP", "STICK", "STOP", "STRIG", "STRING", "SUB", "SWAP", "SYSTEM",
    "TAB", "TAN", "THEN", "TIMER", "TO", "TROFF", "TRON", "TYPE", "UBOUND", "UEVENT", "UNLOCK",
    "UNTIL", "USING", "VAL", "VARPTR", "VARSEG", "VIEW", "WAIT", "WEND", "WHILE", "WIDTH",
    "WINDOW", "WRITE", "XOR",
};
static const char *const kept_string[] = {
    "CHR", "COMMAND", "DATE", "ENVIRON", "ERDEV", "FN", "HEX", "INKEY", "INPUT", "IOCTL", "LCASE",
    "LEFT", "LTRIM", "MID", "MKD", "MKDMBF", "MKI", "MKL", "MKS", "MKSMBF", "OCT", "RIGHT",
    "RTRIM", "SPACE", "STR", "STRING", "TIME", "UCASE", "VARPTR",
};

static int word_in(const char *w, size_t len, const char *const *t, int n) {
    int lo = 0, hi = n - 1;
    while (lo <= hi) {
        int mid = (lo + hi) / 2, c = strncmp(w, t[mid], len);
        if (c == 0 && t[mid][len]) c = -1;
        if (c == 0) return 1;
        if (c < 0) hi = mid - 1; else lo = mid + 1;
    }
    return 0;
}

int word_reserved(const char *name) {
    size_t n = strlen(name);
    char c = n ? name[n - 1] : 0;
    if (c == '$') return word_in(name, n - 1, kept_string, sizeof kept_string / sizeof *kept_string);
    if (c == '%' || c == '&' || c == '!' || c == '#') n--;
    return word_in(name, n, kept, sizeof kept / sizeof *kept);
}

/* The keywords by a hash of their names, made on first use: an open
 * table of indices into keywords[] (+1; 0 is empty) */
#define KW_HASH 512
static unsigned short kw_hash[KW_HASH];

static unsigned kw_bucket(const char *s) {
    unsigned h = 5381;
    while (*s) h = h * 33 + (unsigned char)*s++;
    return h & (KW_HASH - 1);
}

/* TRACE and SPLIT are SLOW BASIC's, and a QuickBASIC program's names:
 * statements only where one begins, TRACE before ON or OFF and SPLIT
 * before its string */
static int own_statement(const lexer_t *lex, token_type_t kw) {
    const char *s = lex->src + lex->pos;
    int first = lex->at_line_start || lex->prev == TOK_COLON || lex->prev == TOK_EOL ||
                lex->prev == TOK_THEN || lex->prev == TOK_ELSE ||
                (lex->prev == TOK_INTEGER_LIT && lex->prev_first);
    if (!first) return 0;
    while (*s == ' ' || *s == '\t') s++;
    if (kw == TOK_SPLIT) return !lex->own_split && (lx_isalpha(*s) || *s == '"');
    if (lx_toupper(s[0]) != 'O') return 0;
    return (lx_toupper(s[1]) == 'N' && !lx_isalnum(s[2])) ||
           (lx_toupper(s[1]) == 'F' && lx_toupper(s[2]) == 'F' && !lx_isalnum(s[3]));
}

static token_type_t lookup_keyword(const char *upper) {
    if (!kw_hash[kw_bucket(keywords[0].name)]) {
        for (int i = 0; keywords[i].name; i++) {
            unsigned b = kw_bucket(keywords[i].name);
            while (kw_hash[b]) b = (b + 1) & (KW_HASH - 1);
            kw_hash[b] = (unsigned short)(i + 1);
        }
    }
    for (unsigned b = kw_bucket(upper); kw_hash[b]; b = (b + 1) & (KW_HASH - 1))
        if (strcmp(upper, keywords[kw_hash[b] - 1].name) == 0)
            return keywords[kw_hash[b] - 1].type;
    return TOK_IDENT;
}

const char *token_type_name(token_type_t type) {
    for (int i = 0; keywords[i].name; i++) {
        if (keywords[i].type == type)
            return keywords[i].name;
    }
    switch (type) {
        case TOK_INTEGER_LIT: return "integer";
        case TOK_DOUBLE_LIT:  return "double";
        case TOK_STRING_LIT:  return "string";
        case TOK_IDENT:       return "identifier";
        case TOK_PLUS:  return "+";
        case TOK_MINUS: return "-";
        case TOK_STAR:  return "*";
        case TOK_SLASH: return "/";
        case TOK_BACKSLASH: return "\\";
        case TOK_CARET: return "^";
        case TOK_EQ:    return "=";
        case TOK_NE:    return "<>";
        case TOK_LT:    return "<";
        case TOK_GT:    return ">";
        case TOK_LE:    return "<=";
        case TOK_GE:    return ">=";
        case TOK_LPAREN:    return "(";
        case TOK_RPAREN:    return ")";
        case TOK_COMMA:     return ",";
        case TOK_SEMICOLON: return ";";
        case TOK_COLON:     return ":";
        case TOK_EOL:   return "end of line";
        case TOK_EOF:   return "end of file";
        default:        return "?";
    }
}

void lexer_init(lexer_t *lex, const char *src, int start_line) {
    lex->src = src;
    lex->pos = 0;
    lex->line = start_line;
    lex->has_cur = 0;
    lex->at_line_start = 1;
    lex->prev = (token_type_t)-1;     /* (none yet) */
    lex->prev_first = 0;
    lex->dynamic = 0;
    lex->err = 0;
    lex->nnotes = lex->capnotes = 0;
    lex->notes = NULL;
}

/* what is no token: the first is the error the program is refused with */
static void bad(lexer_t *lex, error_t err, const char *detail) {
    if (lex->err) return;
    lex->err = err;
    lex->err_line = lex->line;
    snprintf(lex->err_detail, sizeof lex->err_detail, "%s", detail);
}

void lexer_note(lexer_t *lex, const char *code, const char *fmt, const char *what) {
    lex_note_t *n;
    if (lex->nnotes == lex->capnotes) {
        int cap = lex->capnotes ? lex->capnotes * 2 : 8;
        n = realloc(lex->notes, (size_t)cap * sizeof *n);
        if (!n) return;
        lex->notes = n;
        lex->capnotes = cap;
    }
    n = &lex->notes[lex->nnotes++];
    n->line = lex->line;
    n->code = code;
    snprintf(n->detail, sizeof n->detail, fmt, what);
}

/* back to where the text was at, the notes since forgotten */
void lexer_back(lexer_t *lex, const lexer_t *at) {
    lex_note_t *notes = lex->notes;
    int cap = lex->capnotes;
    *lex = *at;
    lex->notes = notes;
    lex->capnotes = cap;
}

/* a statement may begin here: where its line does, after a colon, or
 * after the line's number, THEN or ELSE */
static int statement_start(const lexer_t *lex, int first) {
    return first || (int)lex->prev == -1 || lex->prev == TOK_COLON || lex->prev == TOK_EOL ||
           lex->prev == TOK_THEN || lex->prev == TOK_ELSE || lex->prev == TOK_DATA ||
           (lex->prev_first && (lex->prev == TOK_INTEGER_LIT || lex->prev == TOK_DOUBLE_LIT));
}

/* a comment beginning $DYNAMIC or $STATIC, spaces before the $ and
 * anything after the word (QBasic, probed): how DIMs from here on, in the
 * text's order, make their arrays */
static void metacommand(lexer_t *lex, int skip) {
    const char *t = lex->src + lex->pos + skip;
    while (*t == ' ' || *t == '\t') t++;
    if (*t != '$') return;
    t++;
    if (strncasecmp(t, "DYNAMIC", 7) == 0) lex->dynamic = 1;
    else if (strncasecmp(t, "STATIC", 6) == 0) lex->dynamic = 0;
}

static char peek_char(lexer_t *lex) {
    return lex->src[lex->pos];
}

static char next_char(lexer_t *lex) {
    char c = lex->src[lex->pos];
    if (c) lex->pos++;
    return c;
}

static void skip_spaces(lexer_t *lex) {
    const char *s = lex->src + lex->pos;
    if (*s != ' ' && *s != '\t') return;
    do s++; while (*s == ' ' || *s == '\t');
    lex->pos = (int)(s - lex->src);
}

/* the next token, into *tok (the lexer's own: no copies) */
static void scan_token_raw(lexer_t *lex, token_t *tok);

/* a number QBasic refuses to load though its value would round (QBasic,
 * probed): its first significant digit's power of ten below -32751
 * (1E-32752, .1E-32752; 12E-32752 loads), or n& past a LONG */
static int number_bad(const char *text, char sfx) {
    const char *e = strchr(text, 'E');
    if (sfx == '&' && !e && !strchr(text, '.')) {
        long long v = 0;
        for (const char *q = text; *q >= '0' && *q <= '9'; q++)
            if ((v = v * 10 + (*q - '0')) > 2147483647LL) return 1;
        return 0;
    }
    if (e) {
        long ex = 0;
        int neg = 0, lead = 0, k0 = 0, seen = 0;
        const char *q = e + 1;
        if (*q == '+' || *q == '-') neg = *q++ == '-';
        for (; *q >= '0' && *q <= '9'; q++) if (ex < 1000000) ex = ex * 10 + (*q - '0');
        if (neg) ex = -ex;
        /* the first significant digit's place: its power of ten, unscaled */
        for (q = text; q < e && *q != '.'; q++) lead++;
        for (q = text; q < e; q++) {
            if (*q == '.') continue;
            if (*q != '0') { seen = 1; break; }
        }
        if (!seen) return 0;
        {
            int pos = 0;            /* digits before the significant one, from the start */
            for (q = text; q < e && (*q == '0' || *q == '.'); q++) if (*q != '.') pos++;
            k0 = lead - pos - 1;
        }
        if (ex + k0 < -32751) return 1;
    }
    return 0;
}

static int first_token;        /* (the token being read begins its line) */

/* the next token, marked when it begins a line */
static void scan_token(lexer_t *lex, token_t *tok) {
    int first = first_token = lex->at_line_start;
    scan_token_raw(lex, tok);
    tok->first = (char)first;
    lex->at_line_start = tok->type == TOK_EOL;
}

/* past a _ that ends a line early: the rest of it is a comment (QBasic,
 * probed), and the next line goes on */
static void continuation(lexer_t *lex) {
    while (peek_char(lex) && peek_char(lex) != '\n' && peek_char(lex) != '\r') next_char(lex);
    if (peek_char(lex) == '\r') next_char(lex);
    if (peek_char(lex) == '\n') next_char(lex);
    lex->line++;
}

static void scan_token_raw(lexer_t *lex, token_t *tok) {
    tok->type = (token_type_t)0;
    tok->dval = 0;
    tok->text[0] = '\0';
    tok->suffix = '\0';
    tok->bad = 0;
    tok->line = lex->line;

    skip_spaces(lex);

    char c = peek_char(lex);

    /* End of string */
    if (c == '\0') {
        tok->type = TOK_EOF;
        return;
    }

    /* Newline */
    if (c == '\n') {
        next_char(lex);
        lex->line++;
        tok->type = TOK_EOL;
        return;
    }
    if (c == '\r') {
        next_char(lex);
        if (peek_char(lex) == '\n') next_char(lex);
        lex->line++;
        tok->type = TOK_EOL;
        return;
    }

    /* Comment: ' */
    if (c == '\'') {
        metacommand(lex, 1);    /* (the ' is still to come) */
        /* Skip to end of line */
        while (peek_char(lex) && peek_char(lex) != '\n' && peek_char(lex) != '\r')
            next_char(lex);
        tok->type = TOK_EOL;
        /* Don't consume the newline — let the next scan get it.
           But we return EOL to end this logical line. */
        return;
    }

    /* String literal */
    if (c == '"') {
        next_char(lex); /* consume opening quote */
        int len = 0;
        const char *p = lex->src + lex->pos;
        for (char ch; (ch = *p) && ch != '"' && ch != '\n' && ch != '\r'; p++) {
            if (len < 255) tok->text[len++] = ch;
            else if (len == 255) { len++; bad(lex, ERR_SYNTAX, "a string longer than 255 characters"); }
        }
        if (len > 255) len = 255;
        lex->pos = (int)(p - lex->src);
        tok->text[len] = '\0';
        if (peek_char(lex) == '"')
            next_char(lex); /* consume closing quote */
        tok->type = TOK_STRING_LIT;
        return;
    }

    /* Hex/Octal/Binary literal: &HFF, &O77, &77, &B1010 (this last SLOW
     * BASIC's, and not right after a value: A$ &B$) */
    if (c == '&') {
        next_char(lex); /* consume '&' */
        char prefix = lx_toupper(peek_char(lex));
        int base = 0;
        int value = !first_token && (lex->prev == TOK_IDENT || lex->prev == TOK_STRING_LIT ||
                                     lex->prev == TOK_RPAREN);
        if (prefix == 'H') { base = 16; next_char(lex); }
        else if (prefix == 'O') { base = 8; next_char(lex); }
        else if (prefix >= '0' && prefix <= '7') base = 8;
        else if (prefix == 'B' && !value &&
                 (lex->src[lex->pos + 1] == '0' || lex->src[lex->pos + 1] == '1')) {
            base = 2;
            next_char(lex);
            lexer_note(lex, "not-qb", "&B%s: QuickBASIC has no binary numbers", "...");
        }

        if (base > 0) {
            int len = 0;
            while (1) {
                char d = peek_char(lex);
                int valid = 0;
                if (base == 16) valid = lx_isxdigit(d);
                else if (base == 8) valid = (d >= '0' && d <= '7');
                else valid = (d == '0' || d == '1');
                if (!valid) break;
                if (len < 255) tok->text[len++] = next_char(lex);
                else next_char(lex);
            }
            tok->text[len] = '\0';
            /* &H, &O, &B: up to &HFFFF an INTEGER, its 16 bits signed
             * (&HFFFF is -1), beyond that a LONG's 32 (QBasic) */
            {
                unsigned long long u = strtoull(tok->text, NULL, base);
                char sfx = 0;
                if (peek_char(lex) == '%' || peek_char(lex) == '&')
                    sfx = next_char(lex);
                /* (no digits, more than 32 bits, or 16 with a %: QBasic) */
                if (len == 0 || u > 0xFFFFFFFFu || (sfx == '%' && u > 0xFFFF)) bad(lex, ERR_OVERFLOW, "");
                tok->type = TOK_INTEGER_LIT;
                if (u <= 0xFFFF && sfx != '&') {
                    tok->ival = (int)(short)(unsigned short)u;
                    tok->suffix = '%';
                } else {
                    tok->ival = (int)(unsigned int)u;
                    tok->suffix = '&';
                }
            }
            return;
        }
        /* Bare '&' → string concatenation operator */
        lexer_note(lex, "not-qb", "%s between strings: QuickBASIC has +", "&");
        tok->type = TOK_AMPERSAND;
        return;
    }

    /* Number */
    if (lx_isdigit(c) || (c == '.' && lx_isdigit(lex->src[lex->pos + 1]))) {
        int len = 0;
        int is_double = 0, dexp = 0;
        const char *p = lex->src + lex->pos;
        for (; lx_isdigit(*p); p++) if (len < 255) tok->text[len++] = *p;
        lex->pos = (int)(p - lex->src);
        /* a fraction, possibly empty: "3." is a number */
        if (peek_char(lex) == '.') {
            is_double = 1;
            if (len < 255) tok->text[len++] = next_char(lex);
            else next_char(lex);
            while (lx_isdigit(peek_char(lex))) {
                if (len < 255) tok->text[len++] = next_char(lex);
                else next_char(lex);
            }
        }
        /* Exponent: E or D (GW-BASIC's double), then [+-] and digits, none
         * after a sign being 0 (QBasic); an E with neither is not part of
         * the number */
        if (peek_char(lex) == 'e' || peek_char(lex) == 'E' ||
            peek_char(lex) == 'd' || peek_char(lex) == 'D') {
            const char *q = lex->src + lex->pos + 1;
            if (*q == '+' || *q == '-' || lx_isdigit((unsigned char)*q)) {
                is_double = 1;
                dexp = (peek_char(lex) == 'd' || peek_char(lex) == 'D');
                next_char(lex);
                if (len < 255) tok->text[len++] = 'E';
                if (peek_char(lex) == '+' || peek_char(lex) == '-') {
                    if (len < 255) tok->text[len++] = next_char(lex);
                    else next_char(lex);
                }
                while (lx_isdigit(peek_char(lex))) {
                    if (len < 255) tok->text[len++] = next_char(lex);
                    else next_char(lex);
                }
                if (!lx_isdigit(tok->text[len - 1]) && len < 255) tok->text[len++] = '0';
            }
        }
        tok->text[len] = '\0';
        /* A literal's type, as QuickBASIC gives it: % or & an integer,
         * # or a D exponent a double, ! a single; otherwise an integer
         * when it is one that fits, else a single unless its mantissa has
         * more than 7 digits, leading zeros counted (0.0000001 is a double
         * and 1234567. a single: QBasic's editor shows it, adding the #).
         * tok->suffix says which float: '#' or '!'. */
        {
            char sfx = 0;
            int sig = 0;
            if (peek_char(lex) == '%' || peek_char(lex) == '&' ||
                peek_char(lex) == '#' || peek_char(lex) == '!')
                sfx = next_char(lex);
            for (int i = 0; i < len && tok->text[i] != 'E'; i++)
                if (tok->text[i] != '.') sig++;
            if (is_double && (sfx == '%' || sfx == '&'))
                bad(lex, ERR_SYNTAX, "a point or an exponent in a whole number");
            if (sfx == '%' || sfx == '&') { is_double = 0; tok->suffix = sfx; }
            tok->bad = number_bad(tok->text, sfx);
            if (sfx == '#' || sfx == '!') is_double = 1;
            if (!is_double && len <= 10) {
                /* digits alone (a line number, a count): their value here,
                 * not strtod's; "1.5%" and the like below */
                long long v = 0;
                int i = 0;
                while (i < len && tok->text[i] >= '0' && tok->text[i] <= '9')
                    v = v * 10 + (tok->text[i++] - '0');
                if (i == len) {
                    if (v > 2147483647LL) is_double = 1;
                    else {
                        tok->type = TOK_INTEGER_LIT;
                        tok->ival = (int)v;
                        return;
                    }
                }
            }
            if (!is_double && (len > 10 || atof(tok->text) > 2147483647.0))
                is_double = 1;
            if (is_double)
                tok->suffix = (sfx == '#' || (sfx != '!' && (dexp || sig > 7))) ? '#' : '!';
        }
        if (is_double) {
            tok->type = TOK_DOUBLE_LIT;
            tok->dval = atof(tok->text);
        } else {
            tok->type = TOK_INTEGER_LIT;
            tok->ival = atoi(tok->text);
        }
        return;
    }

    /* Line continuation: a _ that begins no name */
    if (c == '_' && !lx_isalnum(lex->src[lex->pos + 1]) && lex->src[lex->pos + 1] != '_') {
        continuation(lex);
        scan_token_raw(lex, tok);
        return;
    }

    /* Identifier or keyword */
    if (lx_isalpha(c) || c == '_') {
        int len = 0, under = 0;
        char upper[256];
        /* (a dot inside a name is part of it: QuickBASIC's TWO.PI#, a
         * record's field the parser's to tell) */
        const char *q = lex->src + lex->pos;
        for (char ch; lx_isalnum(ch = *q) || ch == '_' || ch == '.'; q++) {
            if (ch == '_') under = 1;
            if (len < 255) {
                tok->text[len] = ch;
                upper[len] = lx_toupper(ch);
                len++;
            }
        }
        lex->pos = (int)(q - lex->src);
        /* a _ last, and nothing but a comment after it: the line goes on */
        if (under && len > 1 && len < 255 && tok->text[len - 1] == '_') {
            const char *q = lex->src + lex->pos;
            while (*q == ' ' || *q == '\t') q++;
            if (*q == '\n' || *q == '\r' || *q == '\'') {
                len--;
                lex->pos--;             /* (the _ is the next token, a continuation) */
                under = memchr(tok->text, '_', (size_t)len) != NULL;
            }
        }
        tok->text[len] = '\0';
        upper[len] = '\0';
        if (len > 63) bad(lex, ERR_SYNTAX, "a name longer than 63 characters");
        else if (len > 40) lexer_note(lex, "name", "%s is longer than 40 characters", upper);
        if (under) lexer_note(lex, "name", "%.60s: no _ in QuickBASIC's names", upper);

        /* Check for type suffix */
        if (peek_char(lex) == '$' || peek_char(lex) == '%' ||
            peek_char(lex) == '#' || peek_char(lex) == '!' ||
            (peek_char(lex) == '&' && lx_toupper(lex->src[lex->pos + 1]) != 'H' &&
             lx_toupper(lex->src[lex->pos + 1]) != 'O')) {
            tok->suffix = next_char(lex);
            /* A! is A: SINGLE is the default type, and the name is kept
             * without its ! (DEFDBL A makes A a double and A! a single in
             * QuickBASIC; here they stay one variable, a single) */
            if (tok->suffix != '!') {
                tok->text[len] = tok->suffix;
                tok->text[len + 1] = '\0';
            }
        }

        /* FN A, spaced, is FNA (QuickBASIC) */
        if (len == 2 && !tok->suffix && strcmp(upper, "FN") == 0 && peek_char(lex) == ' ') {
            int at = lex->pos, n = 0;
            char w[256];
            while (lex->src[at] == ' ') at++;
            while (lx_isalnum(lex->src[at + n]) && n < 250) { w[n] = lx_toupper(lex->src[at + n]); n++; }
            w[n] = '\0';
            if (lx_isalpha(w[0]) && lookup_keyword(w) == TOK_IDENT) {
                lex->pos = at;
                scan_token_raw(lex, tok);
                memmove(tok->text + 2, tok->text, strlen(tok->text) + 1);
                memcpy(tok->text, "FN", 2);
                return;
            }
        }

        /* GO TO and GO SUB, spaced (ECMA-55 allows it, GW-BASIC too) */
        if (!tok->suffix && strcmp(upper, "GO") == 0) {
            int save_pos = lex->pos, n = 0;
            char w[4];
            while (peek_char(lex) == ' ' || peek_char(lex) == '\t')
                next_char(lex);
            while (lx_isalpha(peek_char(lex)) && n < 3)
                w[n++] = lx_toupper(next_char(lex));
            w[n] = '\0';
            if (!lx_isalnum(peek_char(lex)) && strcmp(w, "TO") == 0) {
                tok->type = TOK_GOTO;
                return;
            }
            if (!lx_isalnum(peek_char(lex)) && strcmp(w, "SUB") == 0) {
                tok->type = TOK_GOSUB;
                return;
            }
            lex->pos = save_pos;
        }

        /* Check for keyword (only if no suffix) */
        if (!tok->suffix) {
            token_type_t kw = lookup_keyword(upper);
            if ((kw == TOK_TRACE || kw == TOK_SPLIT) && !own_statement(lex, kw)) kw = TOK_IDENT;
            if (kw != TOK_IDENT) {
                tok->type = kw;
                /* REM: skip rest of line */
                if (kw == TOK_REM) {
                    if (!statement_start(lex, first_token))
                        lexer_note(lex, "end-of-statement", "%s right after another statement, no colon between", "REM");
                    metacommand(lex, 0);
                    while (peek_char(lex) && peek_char(lex) != '\n' && peek_char(lex) != '\r')
                        next_char(lex);
                    tok->type = TOK_EOL;
                    tok->suffix = 'R';      /* (IF c THEN REM is a whole IF, IF c THEN ' is not) */
                }
                return;
            }
        }

        /* Store upper-cased name for case-insensitive lookup */
        strcpy(tok->text, upper);
        if (tok->suffix && tok->suffix != '!') {
            int ulen = (int)strlen(tok->text);
            tok->text[ulen] = tok->suffix;
            tok->text[ulen + 1] = '\0';
        }

        tok->type = TOK_IDENT;
        return;
    }

    /* Operators */
    next_char(lex);
    switch (c) {
        case '+': tok->type = TOK_PLUS; break;
        case '-': tok->type = TOK_MINUS; break;
        case '*': tok->type = TOK_STAR; break;
        case '/': tok->type = TOK_SLASH; break;
        case '\\': tok->type = TOK_BACKSLASH; break;
        case '^': tok->type = TOK_CARET; break;
        case '(': case '[': tok->type = TOK_LPAREN; break;      /* ([ and ] are ( and ) to QBasic) */
        case ')': case ']': tok->type = TOK_RPAREN; break;
        case ',': tok->type = TOK_COMMA; break;
        case ';': tok->type = TOK_SEMICOLON; break;
        case ':': tok->type = TOK_COLON; break;
        case '?': tok->type = TOK_PRINT; break;
        case '=': tok->type = TOK_EQ; break;
        case '#': tok->type = TOK_HASH; break;
        case '.':
            /* Dot must not be followed by a digit (that's a number) */
            tok->type = TOK_DOT; break;
        case '<':
            if (peek_char(lex) == '>') { next_char(lex); tok->type = TOK_NE; }
            else if (peek_char(lex) == '=') { next_char(lex); tok->type = TOK_LE; }
            else tok->type = TOK_LT;
            break;
        case '>':
            if (peek_char(lex) == '=') { next_char(lex); tok->type = TOK_GE; }
            else tok->type = TOK_GT;
            break;
        default:
        {
            char why[40];
            snprintf(why, sizeof why, c > ' ' && c < 127 ? "Unexpected %c" : "Unexpected character %d",
                     (unsigned char)c);
            bad(lex, ERR_SYNTAX, why);
            tok->type = TOK_BAD;
            break;
        }
    }
    return;
}

int lexer_data_item(lexer_t *lex, char *buf, int size, int *quoted) {
    int n = 0;
    char c;
    while (peek_char(lex) == ' ' || peek_char(lex) == '\t')
        next_char(lex);
    *quoted = peek_char(lex) == '"';
    if (*quoted) {
        next_char(lex);
        while ((c = peek_char(lex)) && c != '"' && c != '\n' && c != '\r') {
            next_char(lex);
            if (n < size - 1) buf[n++] = c;
            else bad(lex, ERR_SYNTAX, "a string longer than 255 characters");
        }
        if (peek_char(lex) == '"') next_char(lex);
        while (peek_char(lex) == ' ' || peek_char(lex) == '\t')
            next_char(lex);
    } else {
        while ((c = peek_char(lex)) && c != ',' && c != ':' && c != '\n' && c != '\r') {
            next_char(lex);
            if (n < size - 1) buf[n++] = c;
            else bad(lex, ERR_SYNTAX, "a string longer than 255 characters");
        }
        while (n > 0 && (buf[n - 1] == ' ' || buf[n - 1] == '\t'))
            n--;
    }
    buf[n] = '\0';
    if (peek_char(lex) == ',') {
        next_char(lex);
        return 1;
    }
    return 0;
}

token_t *lexer_peek(lexer_t *lex) {
    if (!lex->has_cur) {
        scan_token(lex, &lex->cur);
        lex->has_cur = 1;
    }
    return &lex->cur;
}

/* (the token's fields and only as much of its text as it has: the
 * text is most of a token, and seldom more than a few characters) */
token_t lexer_next(lexer_t *lex) {
    token_t t;
    if (!lex->has_cur)
        scan_token(lex, &lex->cur);
    lex->has_cur = 0;
    lex->prev = lex->cur.type;
    lex->prev_first = lex->cur.first;
    t.type = lex->cur.type;
    t.line = lex->cur.line;
    t.dval = lex->cur.dval;     /* ival or dval: the bits (no NaN either way) */
    t.suffix = lex->cur.suffix;
    t.first = lex->cur.first;
    t.bad = lex->cur.bad;
    {   /* a few characters, as a rule: copied here, not by two calls */
        char *d = t.text;
        const char *q = lex->cur.text;
        while ((*d++ = *q++) != '\0') ;
    }
    return t;
}

void lexer_skip(lexer_t *lex) {
    if (!lex->has_cur)
        scan_token(lex, &lex->cur);
    lex->has_cur = 0;
    lex->prev = lex->cur.type;
    lex->prev_first = lex->cur.first;
}

int lexer_match(lexer_t *lex, token_type_t type) {
    if (lexer_check(lex, type)) {
        lexer_skip(lex);
        return 1;
    }
    return 0;
}
