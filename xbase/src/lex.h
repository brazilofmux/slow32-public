#ifndef LEX_H
#define LEX_H

#include <stdint.h>
#include "expr.h" 
#include "memvar.h"

typedef enum {
    TOK_EOF = 0,
    TOK_ERROR,
    
    /* Literals */
    TOK_IDENT,
    TOK_STRING,
    TOK_NUMBER,
    TOK_DATE,
    TOK_LOGIC,
    
    /* Operators */
    TOK_PLUS,       /* + */
    TOK_MINUS,      /* - */
    TOK_MUL,        /* * */
    TOK_DIV,        /* / */
    TOK_LPAREN,     /* ( */
    TOK_RPAREN,     /* ) */
    TOK_LBRACKET,   /* [ */
    TOK_RBRACKET,   /* ] */
    TOK_COMMA,      /* , */
    TOK_ARROW,      /* -> */
    
    /* Comparison */
    TOK_EQ,         /* = */
    TOK_NE,         /* <> or # */
    TOK_LT,         /* < */
    TOK_GT,         /* > */
    TOK_LE,         /* <= */
    TOK_GE,         /* >= */
    TOK_SUBSTR,     /* $ */
    TOK_EXACT_EQ,   /* == */
    TOK_POWER,      /* ** or ^ */

    /* Logical Keywords (delimited by dots) */
    TOK_AND,        /* .AND. */
    TOK_OR,         /* .OR. */
    TOK_NOT,        /* .NOT. or ! */
    
    /* Clipper 5: assignment, increment, modulus */
    TOK_ASSIGN,     /* := */
    TOK_ADDEQ,      /* += */
    TOK_SUBEQ,      /* -= */
    TOK_MULEQ,      /* *= */
    TOK_DIVEQ,      /* /= */
    TOK_MODEQ,      /* %= */
    TOK_POWEQ,      /* ^= */
    TOK_INC,        /* ++ */
    TOK_DEC,        /* -- */
    TOK_MOD,        /* % */
    TOK_LBRACE,     /* { : an array literal or a code block */
    TOK_RBRACE,     /* } */
    TOK_PIPE,       /* | */
    TOK_AT,         /* @ : a reference argument */
    TOK_COLON,      /* : the send operator */

    /* Macro */
    TOK_MACRO,      /* & */
    TOK_DOT,        /* . */
    TOK_UNKNOWN
} token_type_t;

typedef struct {
    token_type_t type;
    char text[256];
    /* A string literal longer than text holds: the whole of it (long_len
     * bytes, on the collected heap), text keeping its first 255 */
    char *long_str;
    int long_len;
    double num_val;
    int logic_val;
    int from_macro;    /* it began in a macro's text (&name): a LOCAL is not its name */
    int unterminated;  /* a string literal the line ended inside (dBASE III's error 35) */
    int32_t date_val;
} token_t;

#define MAX_MACRO_NESTING 8

typedef struct lexer {
    const char *input;
    const char *p;
    const char *token_start;
    const char *token_src;     /* where the token began in the input itself: the & of its macro when it came from one */
    const char *macro_src;     /* the & that started the outermost macro being read */
    token_t current;
    token_type_t prev_type;  /* previous token type (for context-sensitive '[') */
    const char *error;

    /* Macro expansion state */
    memvar_store_t *store;
    struct {
        char buf[256];
        const char *p;
    } macro_stack[MAX_MACRO_NESTING];
    int macro_depth;
} lexer_t;

void lexer_init(lexer_t *l, const char *input);
void lexer_init_ext(lexer_t *l, const char *input, memvar_store_t *store);
token_type_t lex_next(lexer_t *l);
/* A TOK_STRING's value, however long */
value_t lex_string_value(const token_t *t);
token_type_t lex_peek(lexer_t *l);

/* Return remaining unconsumed input, expanding macros if necessary.
   Result is stored in out_buf. */
/* Where the current token stands in the line itself: at the & of the
 * macro it came out of, where token_start is in the expansion */
const char *lex_src(const lexer_t *l);
/* src with its &macros replaced by the variables' text (INDEX ON &k keeps
 * the key itself, as dBASE writes it in the header) */
void lex_expand_macros(const char *src, memvar_store_t *store, char *dst, int size);
void lex_get_remaining(lexer_t *l, char *out_buf, int size);
void lex_macro_expand(const char *src, memvar_store_t *store, char *out, int size);

/* Helper to check for keywords with 4-char rule */
int is_keyword(const char *ident, const char *kw);
#define IS_KW(ident, kw) is_keyword(ident, kw)

/* Check if an identifier is a core reserved keyword */
int lex_is_reserved(const char *ident);

#endif
