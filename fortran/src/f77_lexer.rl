/* f77_lexer.rl -- Ragel -G2 token scanner for Fortran 77.
 *
 * Build:  bash gen_lexer.sh   ->  f77_lexer_gen.c
 *
 * Runs over one ASSEMBLED statement at a time (see f77_card.h, which
 * handles the card-image layer: columns, continuations, blank squeezing
 * and Hollerith counts).  By the time the scanner sees text, blanks are
 * gone and case is folded, so the token grammar is ordinary.
 *
 * Two Fortran-specific hazards are handled here:
 *
 *   1. `1.EQ.2` -- longest-match would take `1.` as a REAL constant and
 *      leave `EQ.2`.  The dotted operators are matched at higher
 *      priority, and f77_number() additionally backs off the trailing
 *      dot when what follows is a dotted operator, so the scanner
 *      resumes at the `.` and yields `1` `.EQ.` `2`.
 *
 *   2. There are NO reserved words.  The scanner never classifies a
 *      keyword: `IF`, `DO` and `FORMAT` come back as T_NAME and the
 *      parser decides from context.  This is what lets `DO10I=1.10` be
 *      an assignment while `DO 10 I=1,10` is a loop.
 */

/* === Token kinds === */

#define T_EOF     0
#define T_NAME    1
#define T_ICON    2   /* integer constant          -> lex_ival */
#define T_RCON    3   /* REAL constant             -> lex_dval */
#define T_DCON    4   /* DOUBLE PRECISION constant -> lex_dval */
#define T_SCON    5   /* character / Hollerith     -> lex_sidx, lex_slen */
#define T_LP      6
#define T_RP      7
#define T_COMMA   8
#define T_ASSIGN  9
#define T_PLUS   10
#define T_MINUS  11
#define T_STAR   12
#define T_SLASH  13
#define T_POWER  14   /* ** */
#define T_CONCAT 15   /* // */
#define T_COLON  16
#define T_EQ     17
#define T_NE     18
#define T_LT     19
#define T_LE     20
#define T_GT     21
#define T_GE     22
#define T_AND    23
#define T_OR     24
#define T_NOT    25
#define T_EQV    26
#define T_NEQV   27
#define T_TRUE   28
#define T_FALSE  29
#define T_PCT    30   /* % (Fortran 90: a component of a structure) */
#define T_DOTOP  31   /* .NAME. -- Fortran 90's defined operator -> lex_name */

/* === Current token === */

static int    lx_t;                    /* token kind */
static char   lex_name[F77_MAX_NAME];  /* T_NAME text (upper case) */
static int    lex_namelen;
static int    lex_ival;                /* T_ICON value */
static double lex_dval;                /* T_RCON / T_DCON value */
static char   lex_kind[F77_MAX_NAME];  /* a number's _kind suffix (Fortran 90), "" for none */
/* The parser's: a number with a kind suffix, resolved to its type as it
 * is scanned (f77_kind_lit).  None in the token dump. */
static void (*lx_kind_hook)(void);
static int    lex_sidx;                /* T_SCON: string-pool index */
static int    lex_slen;                /* T_SCON: length in bytes */

/* Scanner state, saved between calls (one statement at a time). */
static char *lx_rp;
static char *lx_rpe;
static int   lx_rcs;
static int   lx_ract;
static char *lx_rts;
static char *lx_rte;

/* === Helpers === */

static void f77_name_tok(char *ts, char *te) {
    int n;
    n = (int)(te - ts);
    /* NAME_'ABC': a named constant's kind before a character constant */
    if (n > 1 && ts[n - 1] == '_' && *te == '\'') f77_error("a kind before a character constant is not supported");
    /* Cut to 63, two long names that differ past there were one name */
    if (n > F77_MAX_NAME - 1) {
        f77_error("a name longer than 63 characters is not supported");
        n = F77_MAX_NAME - 1;
    }
    memcpy(lex_name, ts, n);
    lex_name[n] = 0;
    lex_namelen = n;
    lx_t = T_NAME;
}

/* A character constant, already normalised by the card reader so that
 * '' is the only escape.  Interned into the shared string pool. */
static void f77_string_tok(char *ts, char *te) {
    char buf[F77_MAX_STMT];
    char *p;
    int n;
    p = ts + 1;          /* skip opening quote */
    n = 0;
    while (p < te - 1) {
        if (*p == '\'' && p + 1 < te - 1 && p[1] == '\'') p = p + 1;
        buf[n] = *p;
        n = n + 1;
        p = p + 1;
    }
    lex_sidx = f77_intern_str(buf, n);
    lex_slen = n;
    lx_t = T_SCON;
}

/* The digits' value.  One too large for an INTEGER sets lex_ibig for the
 * parser to refuse where it is a constant (it wrapped: I = 9999999999
 * was 1410065407); 2147483648 itself passes after a minus, for the
 * -2147483648 it is written in (and X - 2147483648 wraps to what it
 * means).  Anywhere else it was -2147483648 without a word. */
static int lex_ibig;
static int lx_prev_t;                   /* the token before this one */
static int f77_digits_val(char *s, char *e) {
    unsigned int v;
    int big;
    v = 0; big = 0;
    while (s < e && *s >= '0' && *s <= '9') {
        if (v > 214748364u || (v == 214748364u && *s > '8')) big = 1;
        v = v * 10u + (unsigned int)(*s - '0');
        s = s + 1;
    }
    if (v == 2147483648u && lx_prev_t != T_MINUS) big = 1;
    lex_ibig = big;
    return (int)v;
}

/* Is `s` the start of a dotted operator?  Used to decide whether a
 * trailing '.' on a numeric literal really belongs to the number. */
static int f77_is_dotop(char *s, char *e) {
    int n;
    if (s >= e || *s != '.') return 0;
    n = 1;
    while (s + n < e && ((s[n] >= 'A' && s[n] <= 'Z'))) n = n + 1;
    if (n == 1) return 0;
    if (s + n >= e || s[n] != '.') return 0;
    return 1;
}

/* A kind after a logical constant (Fortran 90 4.3.2.2): .TRUE._4,
 * .FALSE._LK.  Kept in lex_kind as a number's is; the characters it
 * takes past the constant. */
static int f77_lit_kind(char *te, char *pe) {
    char *q;
    int k;
    lex_kind[0] = 0;
    if (!(te + 1 < pe && *te == '_' && (lx_isalpha(te[1]) || lx_isdigit(te[1])))) return 0;
    q = te + 1;
    k = 0;
    while (q < pe && (lx_isalpha(*q) || lx_isdigit(*q) || *q == '_')) {
        if (k < F77_MAX_NAME - 1) lex_kind[k++] = *q;
        q = q + 1;
    }
    lex_kind[k] = 0;
    return (int)(q - te);
}

/* A REAL or DOUBLE PRECISION constant's value is finite: the decimal is
 * not past the type's largest value. */
static double lex_fdval;                /* a REAL constant's value as a float, rounded once */
static void f77_real_fits(void) {
    if (lex_dval - lex_dval != 0.0)
        f77_error(lx_t == T_DCON ? "a constant too large for DOUBLE PRECISION" : "a constant too large for REAL");
}

/* Scan a numeric literal.  Returns the number of characters actually
 * consumed, which may be FEWER than Ragel matched: `1.EQ.2` matches
 * `1.` but must consume only `1`, leaving the dot to start .EQ. */
static int f77_number(char *ts, char *te, char *pe) {
    char buf[128];
    char *p;
    int n;
    int isreal;
    int isdbl;

    /* Back off a trailing dot that introduces a dotted operator. */
    if (te > ts && te[-1] == '.' && f77_is_dotop(te - 1, pe)) te = te - 1;
    /* A kind suffix (Fortran 90): 1.0_WP, 0._SP, 7_4.  Kept in lex_kind,
     * and the token's length takes it in. */
    lex_kind[0] = 0;
    /* A kind before a character constant, 1_'ABC' (Fortran 90 4.3.2.1):
     * refused by name; it was "unexpected text after the statement". */
    if (te + 1 < pe && *te == '_' && te[1] == '\'') f77_error("a kind before a character constant is not supported");
    if (te + 1 < pe && *te == '_' && (lx_isalpha(te[1]) || lx_isdigit(te[1]))) {
        char *q;
        int k;
        q = te + 1;
        k = 0;
        while (q < pe && (lx_isalpha(*q) || lx_isdigit(*q) || *q == '_')) {
            if (k < F77_MAX_NAME - 1) lex_kind[k++] = *q;
            q = q + 1;
        }
        lex_kind[k] = 0;
    }

    isreal = 0;
    isdbl = 0;
    n = 0;
    p = ts;
    while (p < te && n < 127) {
        if (*p == '.') isreal = 1;
        if (*p == 'D' || *p == 'd') { isdbl = 1; isreal = 1; buf[n] = 'E'; }
        else if (*p == 'E' || *p == 'e') { isreal = 1; buf[n] = 'E'; }
        else buf[n] = *p;
        n = n + 1;
        p = p + 1;
    }
    buf[n] = 0;

    if (!isreal) {
        lex_ival = f77_digits_val(ts, te);
        lx_t = T_ICON;
    } else {
        /* A REAL constant is the float nearest the decimal, rounded once:
         * through the double nearest it, 1.00000005960464477550 was
         * 3F800000 and not 3F800001.  A kind after it says which
         * (f77_kind_lit); without one, here.  Past the type's range is
         * an error: it was an infinity without a word. */
        lex_dval = strtod(buf, NULL);
        lex_fdval = isdbl ? lex_dval : (double)strtof(buf, NULL);
        lx_t = isdbl ? T_DCON : T_RCON;
        if (!lex_kind[0]) {
            if (!isdbl) lex_dval = lex_fdval;
            f77_real_fits();
        }
    }
    if (lex_kind[0]) return (int)(te - ts) + 1 + (int)strlen(lex_kind);
    return (int)(te - ts);
}

%%{
    machine f77_lexer;

    # --- Dotted operators.  Listed ahead of numeric literals so that a
    # --- position like `.EQ.` is never mistaken for `.5`-style syntax.
    dotop = '.EQ.' | '.NE.' | '.LT.' | '.LE.' | '.GT.' | '.GE.'
          | '.AND.' | '.OR.' | '.NOT.' | '.EQV.' | '.NEQV.'
          | '.TRUE.' | '.FALSE.';

    main := |*

        '.EQ.'    => { lx_t = T_EQ;    fbreak; };
        '.NE.'    => { lx_t = T_NE;    fbreak; };
        '.LT.'    => { lx_t = T_LT;    fbreak; };
        '.LE.'    => { lx_t = T_LE;    fbreak; };
        '.GT.'    => { lx_t = T_GT;    fbreak; };
        '.GE.'    => { lx_t = T_GE;    fbreak; };
        '.AND.'   => { lx_t = T_AND;   fbreak; };
        '.OR.'    => { lx_t = T_OR;    fbreak; };
        '.NOT.'   => { lx_t = T_NOT;   fbreak; };
        '.EQV.'   => { lx_t = T_EQV;   fbreak; };
        '.NEQV.'  => { lx_t = T_NEQV;  fbreak; };
        '.TRUE.'  => { lx_t = T_TRUE;  p = p + f77_lit_kind(te, pe); fbreak; };
        '.FALSE.' => { lx_t = T_FALSE; p = p + f77_lit_kind(te, pe); fbreak; };
        # a defined operator (Fortran 90): the intrinsic ones above win
        # by their order, a number's '.' by being longer
        '.' [A-Za-z]+ '.' => { f77_name_tok(ts + 1, te - 1); lx_t = T_DOTOP; fbreak; };

        # --- Numeric literals (longest-match first) ---
        [0-9]+ '.' [0-9]* ([EeDd] [+\-]? [0-9]+)? => {
            p = ts + f77_number(ts, te, pe) - 1;
            fbreak;
        };
        '.' [0-9]+ ([EeDd] [+\-]? [0-9]+)? => {
            p = ts + f77_number(ts, te, pe) - 1;
            fbreak;
        };
        [0-9]+ [EeDd] [+\-]? [0-9]+ => {
            p = ts + f77_number(ts, te, pe) - 1;
            fbreak;
        };
        [0-9]+ => {
            p = ts + f77_number(ts, te, pe) - 1;
            fbreak;
        };

        # --- Character constants ('' is the embedded quote) ---
        '\'' ( [^'] | '\'\'' )* '\'' => { f77_string_tok(ts, te); fbreak; };

        # --- Names.  NOT classified: F77 has no reserved words. ---
        [A-Za-z_$] [A-Za-z0-9_$]* => { f77_name_tok(ts, te); fbreak; };

        # --- Operators and punctuation ---
        '**' => { lx_t = T_POWER;  fbreak; };
        '//' => { lx_t = T_CONCAT; fbreak; };
        '('  => { lx_t = T_LP;     fbreak; };
        ')'  => { lx_t = T_RP;     fbreak; };
        ','  => { lx_t = T_COMMA;  fbreak; };
        '='  => { lx_t = T_ASSIGN; fbreak; };
        # Fortran 90's relational operators, the dotted ones' twins
        '==' => { lx_t = T_EQ;     fbreak; };
        '/=' => { lx_t = T_NE;     fbreak; };
        '<'  => { lx_t = T_LT;     fbreak; };
        '<=' => { lx_t = T_LE;     fbreak; };
        '>'  => { lx_t = T_GT;     fbreak; };
        '>=' => { lx_t = T_GE;     fbreak; };
        '+'  => { lx_t = T_PLUS;   fbreak; };
        '-'  => { lx_t = T_MINUS;  fbreak; };
        '*'  => { lx_t = T_STAR;   fbreak; };
        '/'  => { lx_t = T_SLASH;  fbreak; };
        ':'  => { lx_t = T_COLON;  fbreak; };
        '%'  => { lx_t = T_PCT;    fbreak; };

        # Stray blanks cannot occur (the card reader squeezed them), but
        # tolerate them so a hand-fed statement still scans.
        [ \t]+ => { /* skip */ };

    *|;
}%%

%% write data;

/* Point the scanner at the statement the card reader just assembled. */
static void f77_lex_stmt_init(void) {
    int cs;
    int act;
    char *ts;
    char *te;
    lx_rp = lx_stmt;
    lx_rpe = lx_stmt + lx_stmt_len;
    %% write init;
    lx_rcs = cs;
    lx_ract = act;
    lx_rts = ts;
    lx_rte = te;
    lx_t = T_EOF;
}

/* Scan one token from the current statement. */
static void f77_tok(void) {
    char *p;
    char *pe;
    char *eof;
    char *ts;
    char *te;
    int cs;
    int act;

    p = lx_rp;
    pe = lx_rpe;
    eof = pe;
    cs = lx_rcs;
    act = lx_ract;
    ts = lx_rts;
    te = lx_rte;

    lx_prev_t = lx_t;
    lx_t = T_EOF;
    if (p >= pe) return;

    %% write exec;

    lx_rp = p;
    lx_rcs = cs;
    lx_ract = act;
    lx_rts = ts;
    lx_rte = te;
    if ((lx_t == T_ICON || lx_t == T_RCON || lx_t == T_DCON || lx_t == T_TRUE || lx_t == T_FALSE) &&
        lex_kind[0] && lx_kind_hook) lx_kind_hook();
}
