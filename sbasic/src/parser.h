#ifndef SBASIC_PARSER_H
#define SBASIC_PARSER_H

#include "ast.h"
#include "lexer.h"
#include "error.h"

/* a declared name: x of DIM x AS LONG, of CONST x, a parameter, a
 * FUNCTION's.  Written alone it is name; with a type's suffix too, when
 * that is the declaration's type (x& is x there) */
typedef struct {
    char key[64];               /* its name, no suffix */
    char name[64];              /* the name it has in the tree: with its type's suffix */
    signed char type;           /* a val_type_t; -1: a record, or a type not known */
    unsigned char array;        /* 0 a variable, 1 an array, 2 either (a FUNCTION's) */
    unsigned char shared;       /* the main program's, seen in every procedure */
    unsigned char as;           /* typed by AS, or a CONST: no other suffix may follow the name */
    unsigned char constant;     /* a CONST's: a value, where a variable would go by reference */
    unsigned char alone;        /* the name without a suffix is this */
    unsigned char rec;          /* a record, or an array of them: no suffix may follow the name */
} decl_t;

typedef struct { char name[64]; int known; value_t v; } const_t;

typedef struct { char name[64]; val_type_t type; } field_t;

typedef struct {
    lexer_t lex;
    error_t error;
    int error_line;
    char error_detail[128];
    /* the names DIM ... AS a TYPE (or a parameter AS one) made records so
     * far: rec.field is a field of one; any other name with a dot is a
     * name (QuickBASIC's, TWO.PI#, SUB summer.day) */
    char records[256][64];
    int nrecords;
    /* COMMON SHARED a() AS type: each such array's type, for its DIM or
     * REDIM later without AS (QBasic types it by the COMMON) */
    struct { char name[64]; int type; char rec[64]; int fixlen; } commons[64];
    int ncommons;
    /* QuickBASIC's DEFtype is the text's: a name with no suffix takes the
     * suffix of the DEFtype in force where it is written (x under DEFINT
     * is x%, and x! another variable) -- the parser writes it so; the
     * names a CONST or an AS gave keep theirs */
    val_type_t deftype[26];
    char (*common_arrays)[64];  /* arrays named in a COMMON so far: a DIM after that is dynamic */
    int ncommon_arrays;
    decl_t *decls;              /* the names declared with a type of their own */
    int ndecls, capdecls;
    char (*funcs)[64];          /* the FUNCTIONs declared or defined so far, with no suffix */
    int nfuncs;
    int has_func;       /* the word FUNCTION is in the text */
    const char *func_now;       /* the one being read, or NULL */
    int scope;                  /* the procedure's first in decls, -1 in the main program */
    int scope_consts;           /* and in consts; 0 there */
    int was_const;              /* the name last made its tree's is a CONST's */
    int array_word;             /* the name next is an array's, though no ( follows it */
    field_t *fields;            /* every TYPE's fields so far */
    int nfields;
    const_t *consts;            /* the CONSTs so far */
    int nconsts, capconsts;
    int blocks;                 /* blocks open: 0 at the main program's own level */
    int in_def_fn;              /* in DEF FNname ... END DEF */
    int in_proc;                /* in a SUB (1) or a FUNCTION (2) */
    int expr_depth, expr_length;        /* the expression being read: nested, its operators */
    int in_do, in_while;        /* the DOs and WHILEs open */
    int explicit_names;         /* OPTION EXPLICIT has been read */
    int wide_calls;             /* a name(...) of more than 8 has been read */
    int unended;                /* the last block read ended with the program */
} parser_t;

/* Initialize parser */
void parser_init(parser_t *p, const char *src, int start_line);

/* Parse all statements until EOF. Returns linked list of statements.
   On error, sets p->error and p->error_line, returns partial parse or NULL. */
stmt_t *parser_parse(parser_t *p);

/* Parse a single statement (for REPL one-line input) */
stmt_t *parser_parse_line(parser_t *p);

/* Check if the most recent parse had an error */
int parser_had_error(parser_t *p);

/* the lexer's notes of the program last read, for strict_check */
extern lex_note_t *parser_notes;
extern int parser_nnotes;

#endif
