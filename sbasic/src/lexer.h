#ifndef SBASIC_LEXER_H
#define SBASIC_LEXER_H

typedef enum {
    /* Literals */
    TOK_INTEGER_LIT,    /* 42 */
    TOK_DOUBLE_LIT,     /* 3.14 */
    TOK_STRING_LIT,     /* "hello" */
    TOK_IDENT,          /* variable or function name (with suffix) */

    /* Operators */
    TOK_PLUS, TOK_MINUS, TOK_STAR, TOK_SLASH,
    TOK_BACKSLASH,      /* \ integer division */
    TOK_CARET,          /* ^ power */
    TOK_EQ, TOK_NE,     /* = <> */
    TOK_LT, TOK_GT, TOK_LE, TOK_GE,
    TOK_LPAREN, TOK_RPAREN,
    TOK_COMMA, TOK_SEMICOLON, TOK_COLON,

    /* Keywords */
    TOK_PRINT, TOK_INPUT, TOK_LET,
    TOK_CLS, TOK_LOCATE, TOK_COLOR,
    TOK_IF, TOK_THEN, TOK_ELSE, TOK_END,
    TOK_FOR, TOK_TO, TOK_STEP, TOK_NEXT,
    TOK_WHILE, TOK_WEND,
    TOK_AND, TOK_OR, TOK_NOT, TOK_MOD,
    TOK_REM,
    TOK_DIM,

    /* Stage 2 keywords */
    TOK_SUB, TOK_FUNCTION, TOK_CALL,
    TOK_GOTO, TOK_GOSUB, TOK_RETURN,
    TOK_DO, TOK_LOOP, TOK_UNTIL,
    TOK_SELECT, TOK_CASE,
    TOK_EXIT,
    TOK_CONST, TOK_SHARED, TOK_DECLARE,
    TOK_AS, TOK_IS,

    /* Stage 3 keywords */
    TOK_DATA, TOK_READ, TOK_RESTORE,
    TOK_ERASE, TOK_REDIM,

    /* Stage 4 keywords */
    TOK_SWAP, TOK_RANDOMIZE, TOK_USING, TOK_SLEEP,

    /* Stage 5 keywords */
    TOK_OPEN, TOK_CLOSE, TOK_LINE, TOK_WRITE,
    TOK_KILL, TOK_NAME, TOK_HASH,
    TOK_APPEND, TOK_OUTPUT,
    TOK_BINARY, TOK_RANDOM, TOK_GET, TOK_PUT, TOK_SEEK,

    /* Stage 6 keywords */
    TOK_TYPE, TOK_STATIC, TOK_ON, TOK_ERROR,
    TOK_RESUME, TOK_DEFINT, TOK_DEFDBL, TOK_DEFSTR, TOK_DEFSNG, TOK_DEFLNG,
    TOK_DOT,

    /* Extra keywords */
    TOK_BEEP, TOK_TRACE, TOK_SPLIT, TOK_XOR, TOK_IMP, TOK_EQV, TOK_ELSEIF,
    TOK_AMPERSAND,
    TOK_DEF,
    TOK_SHELL,
    TOK_CHDIR, TOK_MKDIR, TOK_RMDIR,
    TOK_LPRINT,
    TOK_POKE, TOK_SCREEN,
    TOK_FIELD, TOK_LSET, TOK_RSET,
    TOK_WIDTH, TOK_CHAIN, TOK_PCOPY,
    TOK_KEY, TOK_SOUND, TOK_PLAY,
    TOK_CLEAR, TOK_ENVIRON, TOK_VIEW,
    TOK_PALETTE, TOK_WAIT, TOK_OUT,
    TOK_COMMON,
    TOK_PSET, TOK_PRESET, TOK_CIRCLE, TOK_PAINT, TOK_DRAW,

    /* REPL commands */
    TOK_RUN, TOK_LIST, TOK_NEW, TOK_LOAD, TOK_SAVE, TOK_BYE,

    /* Control */
    TOK_EOL,            /* end of line */
    TOK_BAD,        /* what is no token: lexer_t's err says why */
    TOK_EOF,            /* end of input */
} token_type_t;

typedef struct {
    token_type_t type;
    int line;
    /* For literals/identifiers */
    union {
        int ival;
        double dval;
    };
    char text[256];     /* original text (for idents, strings) */
    char suffix;        /* type suffix: '%', '#', '$', or '\0' */
    char first;         /* the line's first token (a name then : is a label) */
    char bad;           /* a number QBasic will not load: its exponent past its
                         * range (3E-99999), or n& past a LONG */
} token_t;

typedef struct {
    int line;
    const char *code;   /* strict.h's finding */
    char detail[80];
} lex_note_t;

typedef struct {
    const char *src;    /* source text */
    int pos;            /* current position */
    int line;           /* current line number */
    token_t cur;        /* current (peeked) token */
    int has_cur;        /* whether cur is valid */
    int at_line_start;  /* the next token begins a line */
    token_type_t prev;  /* the token consumed last (-1: none yet), and whether it began its line */
    int prev_first;
    int own_split;      /* the program has a SUB SPLIT: the word is its */
    int dynamic;        /* '$DYNAMIC seen, and no '$STATIC since */
    int err;            /* the first thing in the text that is no token, an error_t */
    int err_line;
    char err_detail[64];
    int nnotes;         /* what QBasic refuses and these tokens do not show (strict.c) */
    int capnotes;
    lex_note_t *notes;
} lexer_t;

/* is name, its type character last if it has one, a word QBasic keeps */
int word_reserved(const char *name);

/* what QBasic refuses here and we take, for strict_check */
void lexer_note(lexer_t *lex, const char *code, const char *fmt, const char *what);
void lexer_back(lexer_t *lex, const lexer_t *at);

/* Initialize lexer with source text */
void lexer_init(lexer_t *lex, const char *src, int start_line);

/* Peek at current token without consuming */
token_t *lexer_peek(lexer_t *lex);

/* Consume and return current token */
token_t lexer_next(lexer_t *lex);

/* Consume the current token, its value not wanted */
void lexer_skip(lexer_t *lex);

/* Check if current token matches type (without consuming) */
static inline int lexer_check(lexer_t *lex, token_type_t type) {
    return (lex->has_cur ? lex->cur.type : lexer_peek(lex)->type) == type;
}

/* Consume token if it matches type, return 1; else return 0 */
int lexer_match(lexer_t *lex, token_type_t type);

/* One of DATA's items, which are raw text, not tokens: a quoted string,
 * or what runs to the next comma or the end of the statement (a colon
 * or the end of the line) with the spaces around it dropped.  Call with
 * no token peeked.  Returns 1 when a comma followed it (consumed), 0 at
 * the end of the statement (left for the next token). */
int lexer_data_item(lexer_t *lex, char *buf, int size, int *quoted);

/* Return the keyword name for a token type (or NULL) */
const char *token_type_name(token_type_t type);

#endif
