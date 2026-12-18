/* ast.c — Compile expressions to AST, evaluate AST trees.
 *
 * The compile phase mirrors expr.c's recursive descent parser exactly,
 * but builds tree nodes instead of computing values.  The eval phase
 * walks the tree, using the same type-checking and operator semantics
 * as the original parser.
 */

#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <math.h>
#include "report.h"
#include <errno.h>
#include "ast.h"
#include "gc.h"
#include "program.h"
#include "getsys.h"
#include "command.h"
#include "func.h"
#include "memvar.h"
#include "set.h"
#include "date.h"
#include "util.h"
#include "lex.h"
#include "field.h"

/* Forward declaration for func.c */
int func_call(expr_ctx_t *ctx, const char *name, value_t *args, int nargs, value_t *result);

/* ================================================================
 *  Node constructors
 * ================================================================ */

static ast_node_t *node_alloc(ast_type_t type) {
    ast_node_t *n = calloc(1, sizeof(ast_node_t));
    if (n) n->type = type;
    return n;
}

static ast_node_t *node_literal(value_t val) {
    ast_node_t *n = node_alloc(AST_LITERAL);
    if (n) n->literal = val;
    if (val.type == VAL_CHAR && val.ext) gc_pin(val.ext);   /* a tree's text lives as long as the tree */
    return n;
}

static ast_node_t *node_memvar(const char *name) {
    ast_node_t *n = node_alloc(AST_MEMVAR);
    if (n) str_copy(n->name, name, sizeof(n->name));
    return n;
}

static ast_node_t *node_alias_field(const char *alias, const char *field) {
    ast_node_t *n = node_alloc(AST_ALIAS_FIELD);
    if (n) {
        str_copy(n->alias_field.alias, alias, sizeof(n->alias_field.alias));
        str_copy(n->alias_field.field, field, sizeof(n->alias_field.field));
    }
    return n;
}

static ast_node_t *node_array(const char *name, ast_node_t *idx1, ast_node_t *idx2) {
    ast_node_t *n = node_alloc(AST_ARRAY_ACCESS);
    if (n) {
        str_copy(n->array.name, name, sizeof(n->array.name));
        n->array.index1 = idx1;
        n->array.index2 = idx2;
    }
    return n;
}

static ast_node_t *node_literal(value_t v);

static int int_literal(const ast_node_t *n) {
    return n && n->type == AST_LITERAL && n->literal.type == VAL_NUM && n->literal.ndec == 0;
}

static ast_node_t *node_binop(ast_op_t op, ast_node_t *left, ast_node_t *right) {
    ast_node_t *n;
    /* Two integer literals divided with a whole quotient fold to an integer
     * at compile time (10/5 shows 2); at run time / and % take SET
     * DECIMALS (24/4 from variables shows 6.00) */
    if ((op == OP_DIV || op == OP_MOD) && int_literal(left) && int_literal(right) &&
        right->literal.num != 0.0 && !val_dbase_widths()) {   /* Clipper's: dBASE shows 24/4 as 6.00 */
        double q = op == OP_DIV ? left->literal.num / right->literal.num
                                : fmod(left->literal.num, right->literal.num);
        if (q == floor(q)) {
            ast_free(left);
            ast_free(right);
            return node_literal(val_num_dec(q, 0, 0));
        }
    }
    n = node_alloc(AST_BINOP);
    if (n) {
        n->binop.op = op;
        n->binop.left = left;
        n->binop.right = right;
    }
    return n;
}

static ast_node_t *node_unop(ast_op_t op, ast_node_t *child) {
    ast_node_t *n = node_alloc(AST_UNOP);
    if (n) {
        n->unop.op = op;
        n->unop.child = child;
    }
    return n;
}

static ast_node_t *node_call(const char *name, ast_node_t **args, int nargs) {
    ast_node_t *n = node_alloc(AST_FUNC_CALL);
    if (n) {
        str_copy(n->call.name, name, sizeof(n->call.name));
        n->call.args = args;
        n->call.nargs = nargs;
    }
    return n;
}

/* ================================================================
 *  ast_free — recursive
 * ================================================================ */

void ast_free(ast_node_t *node) {
    int i;
    if (!node) return;

    switch (node->type) {
    case AST_LITERAL:
        if (node->literal.type == VAL_CHAR && node->literal.ext) gc_unpin(node->literal.ext);
        break;
    case AST_FIELD:
    case AST_MEMVAR:
    case AST_REF:
        break;
    case AST_ALIAS_FIELD:
        break;
    case AST_MACRO:
        ast_free(node->macro.expr);
        break;
    case AST_ARRAY_ACCESS:
        ast_free(node->array.index1);
        ast_free(node->array.index2);
        break;
    case AST_BINOP:
        ast_free(node->binop.left);
        ast_free(node->binop.right);
        break;
    case AST_UNOP:
        ast_free(node->unop.child);
        break;
    case AST_FUNC_CALL:
        for (i = 0; i < node->call.nargs; i++)
            ast_free(node->call.args[i]);
        free(node->call.args);
        break;
    case AST_ASSIGN:
        ast_free(node->assign.target);
        ast_free(node->assign.value);
        break;
    case AST_INCDEC:
        ast_free(node->incdec.target);
        break;
    case AST_ARRAY_LIT:
        for (i = 0; i < node->list.n; i++)
            ast_free(node->list.elems[i]);
        free(node->list.elems);
        break;
    case AST_INDEX:
        ast_free(node->index.base);
        ast_free(node->index.index);
        break;
    case AST_SEND:
        ast_free(node->send.base);
        for (i = 0; i < node->send.nargs; i++)
            ast_free(node->send.args[i]);
        free(node->send.args);
        break;
    case AST_BLOCK:
        for (i = 0; i < node->block.n; i++)
            ast_free(node->block.exprs[i]);
        free(node->block.exprs);
        free(node->block.params);
        break;
    }
    free(node);
}

/* ================================================================
 *  Compile phase — recursive descent → tree
 * ================================================================ */

/* Forward declarations */
static ast_node_t *ast_parse_expr(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_or(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_and(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_not(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_compare(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_add(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_mul(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_power(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_unary(lexer_t *l, memvar_store_t *store, const char **error);
static ast_node_t *ast_parse_primary(lexer_t *l, memvar_store_t *store, const char **error);

static int is_lvalue(const ast_node_t *n) {
    return n && (n->type == AST_MEMVAR || n->type == AST_ARRAY_ACCESS ||
                 n->type == AST_ALIAS_FIELD || n->type == AST_FIELD ||
                 n->type == AST_INDEX ||
                 (n->type == AST_SEND && !n->send.is_call));
}

/* A block's expressions, e1, e2 ..., into node */
static int parse_block_exprs(lexer_t *l, memvar_store_t *store, const char **error,
                             ast_node_t *node) {
    int cap = 0;
    for (;;) {
        ast_node_t *e = ast_parse_expr(l, store, error);
        if (!e) return -1;
        if (node->block.n == cap) {
            ast_node_t **g;
            cap = cap ? cap * 2 : 4;
            g = realloc(node->block.exprs, (size_t)cap * sizeof(*g));
            if (!g) { ast_free(e); *error = "Out of memory"; return -1; }
            node->block.exprs = g;
        }
        node->block.exprs[node->block.n++] = e;
        if (lex_peek(l) == TOK_COMMA) { lex_next(l); continue; }
        return 0;
    }
}

/* {| p, q | e1, e2, ... }, with the { taken: the parameters, then the
 * expressions (the value is the last) */
static ast_node_t *parse_block(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *node = node_alloc(AST_BLOCK);
    if (!node) { *error = "Out of memory"; return NULL; }
    node->block.params = calloc(MAX_BLOCK_PARAMS, MEMVAR_NAMELEN);
    if (!node->block.params) { free(node); *error = "Out of memory"; return NULL; }
    lex_next(l);   /* | */
    while (lex_peek(l) == TOK_IDENT) {
        if (node->block.nparams >= MAX_BLOCK_PARAMS) { *error = "Too many block parameters"; ast_free(node); return NULL; }
        str_copy(node->block.params[node->block.nparams], l->current.text, MEMVAR_NAMELEN);
        str_upper(node->block.params[node->block.nparams]);
        node->block.nparams++;
        lex_next(l);
        if (lex_peek(l) == TOK_COMMA) lex_next(l);
    }
    if (lex_peek(l) != TOK_PIPE) { *error = "Missing | in code block"; ast_free(node); return NULL; }
    lex_next(l);
    if (parse_block_exprs(l, store, error, node) != 0) { ast_free(node); return NULL; }
    if (lex_peek(l) != TOK_RBRACE) { *error = "Missing } in code block"; ast_free(node); return NULL; }
    lex_next(l);
    return node;
}

/* alias->(e1, e2 ...), the ( taken: the expressions evaluated in the
 * alias's work area, the value the last's.  It is made a call of
 * __ALIASEVAL (clipfn.c) with the alias and a block of the expressions,
 * so that the LOCALs they name are a block's, in a block or out */
static ast_node_t *parse_alias_expr(lexer_t *l, memvar_store_t *store, const char **error,
                                    const char *alias) {
    ast_node_t *node = node_alloc(AST_BLOCK), **args;
    if (!node) { *error = "Out of memory"; return NULL; }
    node->block.params = calloc(MAX_BLOCK_PARAMS, MEMVAR_NAMELEN);
    if (!node->block.params) { free(node); *error = "Out of memory"; return NULL; }
    lex_next(l);   /* ( */
    if (parse_block_exprs(l, store, error, node) != 0) { ast_free(node); return NULL; }
    if (lex_peek(l) != TOK_RPAREN) { *error = "Missing ) in aliased expression"; ast_free(node); return NULL; }
    lex_next(l);
    args = malloc(2 * sizeof(*args));
    if (!args || !(args[0] = node_literal(val_str(alias)))) {
        free(args); ast_free(node); *error = "Out of memory"; return NULL;
    }
    args[1] = node;
    return node_call("__ALIASEVAL", args, 2);
}

/* A deep copy of a tree: a block value keeps its body past the expression
 * (and the expression cache) that made it */
static ast_node_t *ast_clone(const ast_node_t *n) {
    ast_node_t *c;
    int i;
    if (!n) return NULL;
    c = malloc(sizeof(*c));
    if (!c) return NULL;
    *c = *n;
    switch (n->type) {
    case AST_LITERAL:   /* the copy holds the text too */
        if (n->literal.type == VAL_CHAR && n->literal.ext) gc_pin(n->literal.ext);
        break;
    case AST_ARRAY_ACCESS:
        c->array.index1 = ast_clone(n->array.index1);
        c->array.index2 = ast_clone(n->array.index2);
        break;
    case AST_BINOP:
        c->binop.left = ast_clone(n->binop.left);
        c->binop.right = ast_clone(n->binop.right);
        break;
    case AST_UNOP:
        c->unop.child = ast_clone(n->unop.child);
        break;
    case AST_FUNC_CALL:
        c->call.args = n->call.nargs ? malloc((size_t)n->call.nargs * sizeof(ast_node_t *)) : NULL;
        for (i = 0; i < n->call.nargs; i++) c->call.args[i] = ast_clone(n->call.args[i]);
        break;
    case AST_ASSIGN:
        c->assign.target = ast_clone(n->assign.target);
        c->assign.value = ast_clone(n->assign.value);
        break;
    case AST_INCDEC:
        c->incdec.target = ast_clone(n->incdec.target);
        break;
    case AST_ARRAY_LIT:
        c->list.elems = n->list.n ? malloc((size_t)n->list.n * sizeof(ast_node_t *)) : NULL;
        for (i = 0; i < n->list.n; i++) c->list.elems[i] = ast_clone(n->list.elems[i]);
        break;
    case AST_INDEX:
        c->index.base = ast_clone(n->index.base);
        c->index.index = ast_clone(n->index.index);
        break;
    case AST_MACRO:
        c->macro.expr = ast_clone(n->macro.expr);
        break;
    case AST_SEND:
        c->send.base = ast_clone(n->send.base);
        c->send.args = n->send.nargs ? malloc((size_t)n->send.nargs * sizeof(ast_node_t *)) : NULL;
        for (i = 0; i < n->send.nargs; i++) c->send.args[i] = ast_clone(n->send.args[i]);
        break;
    case AST_BLOCK:
        c->block.params = malloc(MAX_BLOCK_PARAMS * MEMVAR_NAMELEN);
        if (c->block.params) memcpy(c->block.params, n->block.params, MAX_BLOCK_PARAMS * MEMVAR_NAMELEN);
        c->block.exprs = malloc((size_t)(n->block.n ? n->block.n : 1) * sizeof(ast_node_t *));
        for (i = 0; i < n->block.n; i++) c->block.exprs[i] = ast_clone(n->block.exprs[i]);
        break;
    default:
        break;
    }
    return c;
}

/* primary [ i ] [ i, j ] ...: x[i,j] is x[i][j]; and primary:name or
 * primary:name(args), the send operator, in the same chain */
static ast_node_t *parse_postfix_index(lexer_t *l, memvar_store_t *store, const char **error,
                                       ast_node_t *base) {
    while (base && (lex_peek(l) == TOK_LBRACKET || lex_peek(l) == TOK_COLON)) {
        if (lex_peek(l) == TOK_COLON) {
            ast_node_t *n;
            lex_next(l);
            if (lex_peek(l) != TOK_IDENT) {
                *error = "Expected a name after :";
                ast_free(base);
                return NULL;
            }
            n = node_alloc(AST_SEND);
            if (!n) { ast_free(base); *error = "Out of memory"; return NULL; }
            str_copy(n->send.name, l->current.text, sizeof(n->send.name));
            n->send.base = base;
            base = n;
            lex_next(l);
            if (lex_peek(l) == TOK_LPAREN) {
                n->send.is_call = 1;
                lex_next(l);
                while (lex_peek(l) != TOK_RPAREN) {
                    ast_node_t *arg = lex_peek(l) == TOK_COMMA ? node_literal(val_nil()) : ast_parse_expr(l, store, error);
                    ast_node_t **grown;
                    if (!arg) { ast_free(base); return NULL; }
                    grown = realloc(n->send.args, (size_t)(n->send.nargs + 1) * sizeof(ast_node_t *));
                    if (!grown) { ast_free(arg); ast_free(base); *error = "Out of memory"; return NULL; }
                    n->send.args = grown;
                    n->send.args[n->send.nargs++] = arg;
                    if (lex_peek(l) != TOK_COMMA) break;
                    lex_next(l);
                }
                if (lex_peek(l) != TOK_RPAREN) {
                    *error = "Missing closing parenthesis";
                    ast_free(base);
                    return NULL;
                }
                lex_next(l);
            }
            continue;
        }
        lex_next(l);
        for (;;) {
            ast_node_t *idx = ast_parse_expr(l, store, error);
            ast_node_t *n;
            if (!idx) { ast_free(base); return NULL; }
            n = node_alloc(AST_INDEX);
            if (!n) { ast_free(base); ast_free(idx); *error = "Out of memory"; return NULL; }
            n->index.base = base;
            n->index.index = idx;
            base = n;
            if (lex_peek(l) != TOK_COMMA) break;
            lex_next(l);
        }
        if (lex_peek(l) != TOK_RBRACKET) {
            *error = "Missing ]";
            ast_free(base);
            return NULL;
        }
        lex_next(l);
    }
    return base;
}

/* expr → or_expr [ (:= | += | -= | *= | /= | %= | ^=) expr ]  (right associative) */
static ast_node_t *ast_parse_expr(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_or(l, store, error);
    token_type_t t;
    ast_op_t op;
    if (!left) return NULL;
    t = lex_peek(l);
    switch (t) {
    case TOK_ASSIGN: op = OP_NONE; break;
    case TOK_ADDEQ:  op = OP_ADD; break;
    case TOK_SUBEQ:  op = OP_SUB; break;
    case TOK_MULEQ:  op = OP_MUL; break;
    case TOK_DIVEQ:  op = OP_DIV; break;
    case TOK_MODEQ:  op = OP_MOD; break;
    case TOK_POWEQ:  op = OP_POWER; break;
    default: return left;
    }
    if (!is_lvalue(left)) {
        *error = "Invalid assignment target";
        ast_free(left);
        return NULL;
    }
    lex_next(l);
    {
        ast_node_t *value = ast_parse_expr(l, store, error);
        ast_node_t *n;
        if (!value) { ast_free(left); return NULL; }
        n = node_alloc(AST_ASSIGN);
        if (!n) { ast_free(left); ast_free(value); *error = "Out of memory"; return NULL; }
        n->assign.op = op;
        n->assign.target = left;
        n->assign.value = value;
        return n;
    }
}

static ast_node_t *node_incdec(int delta, int prefix, ast_node_t *target, const char **error) {
    ast_node_t *n;
    if (!is_lvalue(target)) {
        *error = "Invalid ++ or -- operand";
        ast_free(target);
        return NULL;
    }
    n = node_alloc(AST_INCDEC);
    if (!n) { ast_free(target); *error = "Out of memory"; return NULL; }
    n->incdec.delta = delta;
    n->incdec.prefix = prefix;
    n->incdec.target = target;
    return n;
}

/* or_expr → and_expr [ .OR. and_expr ]* */
static ast_node_t *ast_parse_or(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_and(l, store, error);
    if (!left) return NULL;

    while (lex_peek(l) == TOK_OR) {
        ast_node_t *right;
        lex_next(l);
        right = ast_parse_and(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(OP_OR, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* and_expr → not_expr [ .AND. not_expr ]* */
static ast_node_t *ast_parse_and(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_not(l, store, error);
    if (!left) return NULL;

    while (lex_peek(l) == TOK_AND) {
        ast_node_t *right;
        lex_next(l);
        right = ast_parse_not(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(OP_AND, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* not_expr → [.NOT.] compare */
static ast_node_t *ast_parse_not(lexer_t *l, memvar_store_t *store, const char **error) {
    if (lex_peek(l) == TOK_NOT) {
        ast_node_t *child;
        lex_next(l);
        child = ast_parse_compare(l, store, error);
        if (!child) return NULL;
        return node_unop(OP_NOT, child);
    }
    return ast_parse_compare(l, store, error);
}

/* compare → add_expr [ (= | == | <> | # | < | > | <= | >= | $) add_expr ] */
static ast_node_t *ast_parse_compare(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_add(l, store, error);
    if (!left) return NULL;

    {
        token_type_t op = lex_peek(l);
        ast_op_t ast_op;
        ast_node_t *right;

        switch (op) {
        case TOK_EQ:       ast_op = OP_EQ;       break;
        case TOK_EXACT_EQ: ast_op = OP_EXACT_EQ; break;
        case TOK_NE:       ast_op = OP_NE;       break;
        case TOK_LT:       ast_op = OP_LT;       break;
        case TOK_GT:       ast_op = OP_GT;       break;
        case TOK_LE:       ast_op = OP_LE;       break;
        case TOK_GE:       ast_op = OP_GE;       break;
        case TOK_SUBSTR:   ast_op = OP_SUBSTR;   break;
        default:           return left;  /* no comparison operator */
        }

        lex_next(l);
        right = ast_parse_add(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(ast_op, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* add_expr → mul_expr [ (+ | -) mul_expr ]* */
static ast_node_t *ast_parse_add(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_mul(l, store, error);
    if (!left) return NULL;

    for (;;) {
        token_type_t op = lex_peek(l);
        ast_op_t ast_op;
        ast_node_t *right;

        if (op == TOK_PLUS)       ast_op = OP_ADD;
        else if (op == TOK_MINUS) ast_op = OP_SUB;
        else break;

        lex_next(l);
        right = ast_parse_mul(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(ast_op, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* mul_expr → power_expr [ (* | /) power_expr ]* */
static ast_node_t *ast_parse_mul(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_power(l, store, error);
    if (!left) return NULL;

    for (;;) {
        token_type_t op = lex_peek(l);
        ast_op_t ast_op;
        ast_node_t *right;

        if (op == TOK_MUL)       ast_op = OP_MUL;
        else if (op == TOK_DIV)  ast_op = OP_DIV;
        else if (op == TOK_MOD)  ast_op = OP_MOD;
        else break;

        lex_next(l);
        right = ast_parse_power(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(ast_op, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* power_expr → unary { (** | ^) unary }, from the left: 2 ^ 3 ^ 2 is 64
 * (dBASE III); it read 2 ^ 3 and dropped the rest */
static ast_node_t *ast_parse_power(lexer_t *l, memvar_store_t *store, const char **error) {
    ast_node_t *left = ast_parse_unary(l, store, error);
    if (!left) return NULL;

    while (lex_peek(l) == TOK_POWER) {
        ast_node_t *right;
        lex_next(l);
        right = ast_parse_unary(l, store, error);
        if (!right) { ast_free(left); return NULL; }
        left = node_binop(OP_POWER, left, right);
        if (!left) { *error = "Out of memory"; return NULL; }
    }
    return left;
}

/* unary → [-|+] primary */
static ast_node_t *ast_parse_unary(lexer_t *l, memvar_store_t *store, const char **error) {
    token_type_t op = lex_peek(l);

    if (op == TOK_MINUS) {
        ast_node_t *child;
        lex_next(l);
        child = ast_parse_primary(l, store, error);
        if (!child) return NULL;
        return node_unop(OP_NEGATE, child);
    }

    if (op == TOK_PLUS) {
        lex_next(l);
    }

    if (op == TOK_AT) {   /* @name, in a call's arguments */
        ast_node_t *n;
        lex_next(l);
        if (lex_peek(l) != TOK_IDENT) { *error = "Expected a variable after @"; return NULL; }
        n = node_alloc(AST_REF);
        if (!n) { *error = "Out of memory"; return NULL; }
        str_copy(n->name, l->current.text, sizeof(n->name));
        lex_next(l);
        return n;
    }

    if (op == TOK_INC || op == TOK_DEC) {   /* prefix ++ / -- */
        ast_node_t *target;
        lex_next(l);
        target = parse_postfix_index(l, store, error, ast_parse_primary(l, store, error));
        if (!target) return NULL;
        return node_incdec(op == TOK_INC ? 1 : -1, 1, target, error);
    }

    {
        ast_node_t *n = parse_postfix_index(l, store, error, ast_parse_primary(l, store, error));
        if (n && (lex_peek(l) == TOK_INC || lex_peek(l) == TOK_DEC) && is_lvalue(n)) {
            int delta = lex_peek(l) == TOK_INC ? 1 : -1;   /* postfix */
            lex_next(l);
            return node_incdec(delta, 0, n, error);
        }
        return n;
    }
}

/* primary → number | string | .T./.F. | {date} | (expr) | func(args) |
 *           alias->field | array[i] | name */
static ast_node_t *ast_parse_primary(lexer_t *l, memvar_store_t *store, const char **error) {
    token_t t = l->current;

    switch (t.type) {
    case TOK_NUMBER:
        lex_next(l);
        return node_literal(val_num_literal(t.num_val, t.text));

    case TOK_STRING: {
        value_t v;
        if (t.unterminated) {   /* ? "abc: the line ended inside it */
            *error = "Unterminated string";
            return NULL;
        }
        v = lex_string_value(&t);
        lex_next(l);
        return node_literal(v);
    }

    case TOK_LOGIC:
        lex_next(l);
        return node_literal(val_logic(t.logic_val));

    case TOK_DATE:
        lex_next(l);
        return node_literal(val_date(t.date_val));

    case TOK_LBRACE: {   /* { a, b, ... } */
        ast_node_t **elems = NULL;
        int n = 0, cap = 0;
        ast_node_t *node;
        lex_next(l);
        if (lex_peek(l) == TOK_PIPE)
            return parse_block(l, store, error);
        while (lex_peek(l) != TOK_RBRACE) {
            ast_node_t *e = ast_parse_expr(l, store, error);
            if (!e || n >= 4096) {
                int k;
                for (k = 0; k < n; k++) ast_free(elems[k]);
                free(elems);
                ast_free(e);
                if (!*error) *error = "Too many array elements";
                return NULL;
            }
            if (n == cap) {
                ast_node_t **g;
                cap = cap ? cap * 2 : 8;
                g = realloc(elems, (size_t)cap * sizeof(*elems));
                if (!g) { ast_free(e); *error = "Out of memory"; return NULL; }
                elems = g;
            }
            elems[n++] = e;
            if (lex_peek(l) == TOK_COMMA) { lex_next(l); continue; }
            if (lex_peek(l) != TOK_RBRACE) {
                int k;
                for (k = 0; k < n; k++) ast_free(elems[k]);
                free(elems);
                *error = "Missing }";
                return NULL;
            }
        }
        lex_next(l);
        node = node_alloc(AST_ARRAY_LIT);
        if (!node) { *error = "Out of memory"; return NULL; }
        node->list.elems = elems;
        node->list.n = n;
        return node;
    }

    case TOK_MACRO: {
        /* &name was expanded by the lexer; &(expr) is a run-time macro:
         * the string the expression gives, compiled when evaluated */
        ast_node_t *inner, *node;
        lex_next(l);
        if (lex_peek(l) != TOK_LPAREN) {
            *error = "Expected identifier after &";
            return NULL;
        }
        lex_next(l);
        inner = ast_parse_expr(l, store, error);
        if (!inner) return NULL;
        if (lex_peek(l) != TOK_RPAREN) {
            *error = "Missing closing parenthesis";
            ast_free(inner);
            return NULL;
        }
        lex_next(l);
        node = node_alloc(AST_MACRO);
        if (!node) { ast_free(inner); *error = "Out of memory"; return NULL; }
        node->macro.expr = inner;
        return node;
    }

    case TOK_LPAREN: {
        ast_node_t *inner;
        lex_next(l);
        inner = ast_parse_expr(l, store, error);
        if (!inner) return NULL;
        if (lex_peek(l) != TOK_RPAREN) {
            *error = "Missing closing parenthesis";
            ast_free(inner);
            return NULL;
        }
        lex_next(l);
        return inner;
    }

    case TOK_IDENT: {
        char name[64];
        str_copy(name, t.text, sizeof(name));
        lex_next(l);

        /* NIL, Clipper's literal (not a call, alias or element) */
        if (str_icmp(name, "NIL") == 0 && lex_peek(l) != TOK_LPAREN &&
            lex_peek(l) != TOK_ARROW && lex_peek(l) != TOK_LBRACKET)
            return node_literal(val_nil());

        /* Check for array indexed access: name[i] or name(i) */
        {
            int is_array = 0;
            if (store) {
                value_t mv;
                if (memvar_find(store, name, &mv) == 0 && mv.type == VAL_ARRAY)
                    is_array = 1;
            }

            if ((is_array && (l->current.type == TOK_LPAREN || l->current.type == TOK_LBRACKET)) ||
                (l->current.type == TOK_LBRACKET)) {
                token_type_t end_type = (l->current.type == TOK_LPAREN) ? TOK_RPAREN : TOK_RBRACKET;
                ast_node_t *idx1, *idx2 = NULL;

                lex_next(l);  /* skip [ or ( */
                idx1 = ast_parse_expr(l, store, error);
                if (!idx1) return NULL;

                if (lex_peek(l) == TOK_COMMA) {
                    lex_next(l);
                    idx2 = ast_parse_expr(l, store, error);
                    if (!idx2) { ast_free(idx1); return NULL; }
                }

                {
                    /* a[i, j, k ...]: the subscripts past the second index
                     * the value in turn (FRMBACK's aReportData[11, nCol, 4]) */
                    ast_node_t *acc = node_array(name, idx1, idx2);
                    while (acc && lex_peek(l) == TOK_COMMA) {
                        ast_node_t *idx, *n;
                        lex_next(l);
                        idx = ast_parse_expr(l, store, error);
                        if (!idx) { ast_free(acc); return NULL; }
                        n = node_alloc(AST_INDEX);
                        if (!n) { ast_free(acc); ast_free(idx); *error = "Out of memory"; return NULL; }
                        n->index.base = acc;
                        n->index.index = idx;
                        acc = n;
                    }
                    if (lex_peek(l) == end_type) {
                        lex_next(l);
                    }
                    return acc;
                }
            }
        }

        /* Check for alias->field reference */
        if (lex_peek(l) == TOK_ARROW) {
            char field_name[64];
            lex_next(l);
            if (lex_peek(l) == TOK_LPAREN) return parse_alias_expr(l, store, error, name);
            if (lex_peek(l) != TOK_IDENT) {
                *error = "Expected field name after ->";
                return NULL;
            }
            str_copy(field_name, l->current.text, sizeof(field_name));
            lex_next(l);
            return node_alias_field(name, field_name);
        }

        /* Function call: name( */
        if (lex_peek(l) == TOK_LPAREN) {
            ast_node_t **args = NULL;
            int nargs = 0;
            int capacity = 0;

            lex_next(l); /* skip ( */

            if (lex_peek(l) != TOK_RPAREN) {
                for (;;) {
                    /* an omitted argument -- f(a, , c) or f(a, ) -- is NIL (Clipper) */
                    ast_node_t *arg = (lex_peek(l) == TOK_COMMA || lex_peek(l) == TOK_RPAREN)
                                      ? node_literal(val_nil()) : ast_parse_expr(l, store, error);
                    if (!arg) {
                        int j;
                        for (j = 0; j < nargs; j++) ast_free(args[j]);
                        free(args);
                        return NULL;
                    }
                    if (nargs >= MAX_FUNC_ARGS) {
                        int j;
                        *error = "Too many function arguments";
                        for (j = 0; j < nargs; j++) ast_free(args[j]);
                        free(args);
                        ast_free(arg);
                        return NULL;
                    }
                    if (nargs >= capacity) {
                        ast_node_t **new_args;
                        capacity = capacity ? capacity * 2 : 4;
                        new_args = realloc(args, capacity * sizeof(ast_node_t *));
                        if (!new_args) {
                            int j;
                            *error = "Out of memory";
                            for (j = 0; j < nargs; j++) ast_free(args[j]);
                            free(args);
                            ast_free(arg);
                            return NULL;
                        }
                        args = new_args;
                    }
                    args[nargs++] = arg;
                    if (lex_peek(l) == TOK_COMMA) { lex_next(l); continue; }
                    break;
                }
            }

            if (lex_peek(l) != TOK_RPAREN) {
                int j;
                *error = "Missing ) in function call";
                for (j = 0; j < nargs; j++) ast_free(args[j]);
                free(args);
                return NULL;
            }
            lex_next(l);

            return node_call(name, args, nargs);
        }

        /* Bare identifier → resolve at eval time (field first, then memvar) */
        {
            ast_node_t *n = node_memvar(name);
            if (n) n->no_locals = (unsigned char)t.from_macro;
            return n;
        }
    }

    default:
        *error = "Unexpected token in expression";
        return NULL;
    }
}

/* ================================================================
 *  Public compile API
 * ================================================================ */

ast_node_t *ast_compile(const char *expr, memvar_store_t *store, const char **error) {
    lexer_t l;
    lexer_init_ext(&l, expr, store);
    *error = NULL;
    return ast_parse_expr(&l, store, error);
}

ast_node_t *ast_compile_adv(const char **pp, memvar_store_t *store, const char **error) {
    lexer_t l;
    ast_node_t *node;
    lexer_init_ext(&l, *pp, store);
    *error = NULL;
    node = ast_parse_expr(&l, store, error);
    *pp = l.token_start;
    return node;
}

/* ================================================================
 *  Eval phase — tree walk
 * ================================================================ */

static int eval_field_from_db(dbf_t *db, const char *name, value_t *result) {
    int idx;
    if (!db || !dbf_is_open(db)) return -1;
    idx = dbf_find_field(db, name);
    if (idx < 0 || !dbf_field_shown(db, idx)) return -1;   /* SET FIELDS hides it */
    {
        char raw[256];
        if (db->current_record == 0) {   /* no record (an empty table): the field blank */
            int w = db->fields[idx].length < (int)sizeof(raw) - 1 ? db->fields[idx].length : (int)sizeof(raw) - 1;
            memset(raw, ' ', (size_t)w);
            raw[w] = '\0';
        } else {
            dbf_get_field_raw(db, idx, raw, sizeof(raw));
        }
        switch (db->fields[idx].type) {
        case 'C':
            if (db->current_record != 0 && db->fields[idx].length > (int)sizeof(raw) - 1) {
                char *text = dbf_get_field_alloc(db, idx);   /* Clipper's wide field, whole */
                *result = val_str(text ? text : raw);
                free(text);
            } else {
                *result = val_str(raw);
            }
            return 0;
        case 'F':
        case 'N': {
            /* a field shows at its own width and decimals */
            int fdec = db->fields[idx].decimals;
            int fw = db->fields[idx].length - (fdec > 0 ? fdec + 1 : 0);
            *result = val_num_dec(field_number(raw), fdec, fw);
            return 0;
        }
        case 'D': *result = val_date(date_from_dbf(raw)); return 0;
        case 'L': *result = val_logic(FIELD_LOGIC_TRUE(raw[0])); return 0;
        case 'M': *result = field_memo_value(db, raw); return 0;
        }
    }
    return -1;
}

/* ---- The operations, one per node kind: ast_eval walks the tree with
 * these, and compiled code (xbc/) calls them directly, so both compute
 * the same thing.  0, or -1 with ctx->error set. ---- */

int ast_eval_field(expr_ctx_t *ctx, const char *name, value_t *result) {
    if (eval_field_from_db(ctx->db, name, result) == 0) return 0;
    snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Field not found: %s", name);
    ctx->error = ctx->err_msg;
    return -1;
}

int ast_eval_name(expr_ctx_t *ctx, const char *name, value_t *result) {
    do {
        /* The routine's LOCAL first -- declared, it is no field (Clipper's
         * compiler binds it); then field-first, then memvar, as
         * parse_primary in expr.c */
        if (ctx->vars && ctx->vars->nlocal && memvar_local_here(ctx->vars, name) &&
            memvar_find(ctx->vars, name, result) == 0)
            return 0;
        if (eval_field_from_db(ctx->db, name, result) == 0) return 0;
        /* memvar_find writes *result only when it finds the name */
        if (ctx->vars && memvar_find(ctx->vars, name, result) == 0)
            return 0;
        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Variable not found: %s", name);
        ctx->error = ctx->err_msg;
    } while (prog_error_retry_here(ctx, ERR_VAR_NOT_FOUND, ctx->error));   /* the handler may make it */
    return -1;
}

int ast_eval_alias_field(expr_ctx_t *ctx, const char *alias, const char *field, value_t *result) {
    if (str_icmp(alias, "M") == 0 || str_icmp(alias, "MEMVAR") == 0) {   /* a memory variable: no LOCAL */
        int found;
        memvar_locals_hidden++;
        found = ctx->vars && memvar_find(ctx->vars, field, result) == 0;
        memvar_locals_hidden--;
        if (found) return 0;
        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Variable not found: %s", field);
        ctx->error = ctx->err_msg;
        return -1;
    }
    if (str_icmp(alias, "FIELD") == 0)
        return ast_eval_field(ctx, field, result);
    if (ctx->area_lookup) {
        dbf_t *adb = ctx->area_lookup(alias);
        int i;
        if (eval_field_from_db(adb, field, result) == 0) return 0;
        if (adb && dbf_is_open(adb) && (i = dbf_find_field(adb, field)) >= 0 && !dbf_field_shown(adb, i)) {
            snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Variable not found: %s", field);   /* SET FIELDS hides it */
            ctx->error = ctx->err_msg;
            return -1;
        }
    }
    snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Cannot resolve %s->%s", alias, field);
    ctx->error = ctx->err_msg;
    return -1;
}

int ast_eval_elem(expr_ctx_t *ctx, const char *name, const value_t *row_v,
                  const value_t *col_v, value_t *result) {
    int row, col = -1, res;   /* col -1: no second index */
    if (row_v->type != VAL_NUM) { ctx->error = "Array index must be numeric"; return -1; }
    row = (int)row_v->num;
    if (col_v) {
        if (col_v->type != VAL_NUM) { ctx->error = "Array index must be numeric"; return -1; }
        col = (int)col_v->num;
    }
    res = memvar_get_elem(ctx->vars, name, row, col, result);
    if (res == 0) return 0;
    if (res == -2) { ctx->error = "Array index out of bounds"; return -1; }
    ctx->error = "Variable is not an array";
    return -1;
}

static int unop_core(expr_ctx_t *ctx, ast_op_t op, const value_t *child, value_t *result) {
    if (op == OP_NEGATE) {
        if (child->type != VAL_NUM) { ctx->error = "Unary minus requires number"; return -1; }
        *result = val_num_dec(-child->num, child->ndec,
                              val_dbase_widths() ? val_int_width(child) + 1 : child->nwidth);   /* the sign's column (dBASE) */
        return 0;
    }
    if (op == OP_NOT) {
        if (child->type != VAL_LOGIC) { ctx->error = "Type mismatch in .NOT."; return -1; }
        *result = val_logic(!child->logic);
        return 0;
    }
    ctx->error = "Unknown unary operator";
    return -1;
}

/* The decimals Clipper gives an arithmetic result: + and - the larger of
 * the two, * their sum, / and ** SET DECIMALS unless the quotient is whole */
static value_t num_result(ast_op_t op, double r, const value_t *left, const value_t *right) {
    int dl = left->ndec, dr = right->ndec;
    if (val_dbase_widths()) {
        /* dBASE III's, measured against it: integer widths n, decimals d */
        int nl = val_int_width(left), nr = val_int_width(right);
        int big = nl > nr ? nl : nr, dmax = dl > dr ? dl : dr;
        switch (op) {
        case OP_ADD: case OP_SUB: case OP_MOD:   /* the wider, and one */
            return val_num_dec(r, dmax, big + 1);
        case OP_MUL:                             /* both, and one */
            return val_num_dec(r, dl + dr, nl + nr + 1);
        case OP_DIV: {                           /* each over the other's decimals, and one */
            int a = nl + dr, b = nr + dl, d = dmax > val_set_decimals ? dmax : val_set_decimals;
            return val_num_dec(r, d, (a > b ? a : b) + 1);
        }
        case OP_POWER: {                         /* ten columns less the left's decimals and point */
            int d = dl > val_set_decimals ? dl : val_set_decimals, w = 10 - (dl > 0 ? dl + 1 : 0);
            return val_num_dec(r, d, w > 1 ? w : 1);   /* 2^3 8.00 in 13, 2.5^2 6.25 in 11 */
        }
        default: break;
        }
    }
    switch (op) {
    case OP_ADD: case OP_SUB: return val_num_dec(r, dl > dr ? dl : dr, 0);
    case OP_MUL:              return val_num_dec(r, dl + dr, 0);
    default:                  return val_num_dec(r, val_set_decimals, 0);
    }
}

/* The first position (0-based) of needle in hay at or after from, bytes
 * compared, lengths honoured; -1 when absent.  The empty string is found
 * nowhere: AT("", "abc") is 0 and "" $ "abc" false in dBASE III */
int val_find(const value_t *hay, const value_t *needle, int from) {
    int hl = val_len(hay), nl = val_len(needle), i;
    const char *h = val_text(hay), *n = val_text(needle);
    if (nl == 0) return -1;
    for (i = from < 0 ? 0 : from; i + nl <= hl; i++)
        if (h[i] == n[0] && memcmp(h + i, n, (size_t)nl) == 0) return i;
    return -1;
}

/* a - b as dBASE III takes it: a difference more than 44 binary places
 * below the larger operand is 0, the last eight bits of the double's 52
 * not counted.  So 0.1 + 0.2 - 0.3 is 0 and 0.1 + 0.2 = 0.3 is true
 * there, and every comparison of numbers is this difference's sign
 * (1 = 1.000000000000056 true, 1.000000000000057 false; 9, 1000 and 1E10
 * measured alike).  Clipper's display (a compiled program) keeps the
 * exact difference. */
static double num_diff(double a, double b) {
    double d = a - b, m = fabs(a) > fabs(b) ? fabs(a) : fabs(b);
    int em, ed;
    if (d == 0 || !isfinite(d) || !val_dbase_widths()) return d;
    (void)frexp(m, &em);
    (void)frexp(d, &ed);
    return ed < em - 44 ? 0.0 : d;
}

/* dBASE III's blank date in arithmetic: plus or minus days it stays
 * blank, and a difference with one is 0 (Clipper counts it as day 0) */
static int blank_date_arith(const value_t *d) {
    return d->date <= 0 && val_dbase_widths();
}

static int binop_core(expr_ctx_t *ctx, ast_op_t op, const value_t *left, const value_t *right,
                      value_t *result) {
    switch (op) {

    /* ---- Arithmetic ---- */
    case OP_ADD:
        if (left->type == VAL_NUM && right->type == VAL_NUM) {
            *result = num_result(op, num_diff(left->num, -right->num), left, right);
        } else if (left->type == VAL_CHAR && right->type == VAL_CHAR) {
            /* String concatenation, any length */
            int ll = val_len(left), rl = val_len(right);
            char *buf = malloc((size_t)ll + (size_t)rl + 1);
            if (!buf) { ctx->error = "Out of memory"; return -1; }
            memcpy(buf, val_text(left), (size_t)ll);
            memcpy(buf + ll, val_text(right), (size_t)rl);
            *result = val_strn(buf, ll + rl);
            free(buf);
        } else if (left->type == VAL_DATE && right->type == VAL_NUM) {
            *result = blank_date_arith(left) ? val_date(0) : val_date(left->date + (int32_t)right->num);
        } else if (left->type == VAL_NUM && right->type == VAL_DATE) {
            *result = blank_date_arith(right) ? val_date(0) : val_date(right->date + (int32_t)left->num);
        } else {
            ctx->error = "Type mismatch in +"; return -1;
        }
        return 0;

    case OP_SUB:
        if (left->type == VAL_NUM && right->type == VAL_NUM) {
            *result = num_result(op, num_diff(left->num, right->num), left, right);
        } else if (left->type == VAL_DATE && right->type == VAL_DATE) {
            *result = blank_date_arith(left) || blank_date_arith(right) ? val_num(0)
                    : val_num((double)(left->date - right->date));
        } else if (left->type == VAL_DATE && right->type == VAL_NUM) {
            *result = blank_date_arith(left) ? val_date(0) : val_date(left->date - (int32_t)right->num);
        } else if (left->type == VAL_CHAR && right->type == VAL_CHAR) {
            /* Clipper/FoxPro-style trim-concat:
               trim trailing spaces from left, append right,
               then append trimmed spaces to preserve total length. */
            char buf[256];
            int len;
            int left_len;
            int trimmed_spaces;
            str_copy(buf, val_text(left), sizeof(buf));
            left_len = strlen(buf);
            len = left_len;
            while (len > 0 && buf[len - 1] == ' ') len--;
            trimmed_spaces = left_len - len;
            buf[len] = '\0';
            {
                int rlen = strlen(val_text(right));
                int avail = (int)sizeof(buf) - 1 - len;
                if (avail > 0) {
                    if (rlen > avail) rlen = avail;
                    memcpy(buf + len, val_text(right), rlen);
                    len += rlen;
                }
            }
            {
                int avail = (int)sizeof(buf) - 1 - len;
                if (avail > 0 && trimmed_spaces > 0) {
                    int add_spaces = trimmed_spaces;
                    if (add_spaces > avail) add_spaces = avail;
                    memset(buf + len, ' ', add_spaces);
                    len += add_spaces;
                }
            }
            buf[len] = '\0';
            *result = val_str(buf);
        } else {
            ctx->error = "Type mismatch in -"; return -1;
        }
        return 0;

    case OP_MUL:
        if (left->type != VAL_NUM || right->type != VAL_NUM) {
            ctx->error = "Type mismatch in * or /"; return -1;
        }
        *result = num_result(op, left->num * right->num, left, right);
        return 0;

    case OP_DIV:
        if (left->type != VAL_NUM || right->type != VAL_NUM) {
            ctx->error = "Type mismatch in * or /"; return -1;
        }
        if (right->num == 0.0) {
            {   /* the operands, for the error's args */
                value_t ops[2];
                ops[0] = *left;
                ops[1] = *right;
                prog_error_args(ops, 2, "/", 1340, "Division by zero");
            }
            if (prog_error_substitute(ctx, ERR_DIV_ZERO, "Division by zero", result)) return 0;
            if (!report_clipper_layout()) {
                /* dBASE III: no error, an overflow -- shown as asterisks,
                 * false to every comparison, an overflow still after
                 * more arithmetic (as a NaN is) */
                *result = num_result(op, NAN, left, right);
                return 0;
            }
            ctx->error = "Division by zero";
            return -1;
        }
        *result = num_result(op, left->num / right->num, left, right);
        return 0;

    case OP_MOD:
        if (left->type != VAL_NUM || right->type != VAL_NUM) {
            ctx->error = "Type mismatch in %"; return -1;
        }
        if (right->num == 0.0) { *result = val_num_dec(0, 0, 0); return 0; }   /* n % 0 is 0 (Clipper; CA's own MOD.PRG counts on it) */
        *result = num_result(OP_MOD, fmod(left->num, right->num), left, right);
        return 0;

    case OP_POWER:
        if (left->type != VAL_NUM || right->type != VAL_NUM) {
            ctx->error = "Type mismatch in **"; return -1;
        }
        {
            double r;
            errno = 0;
            r = pow(left->num, right->num);
            if (!isfinite(r) || errno != 0) {
                ctx->error = "Invalid exponentiation"; return -1;
            }
            *result = num_result(op, r, left, right);
        }
        return 0;

    /* ---- Substring ---- */
    case OP_SUBSTR:
        if (left->type != VAL_CHAR || right->type != VAL_CHAR) {
            ctx->error = "$ requires strings"; return -1;
        }
        *result = val_logic(val_find(right, left, 0) >= 0);
        return 0;

    /* ---- Comparison ---- */
    case OP_EQ: case OP_EXACT_EQ: case OP_NE:
    case OP_LT: case OP_GT: case OP_LE: case OP_GE: {
        int cmp = 0;

        /* NIL equals NIL and nothing else (Clipper); an object only itself */
        if ((left->type == VAL_NIL || right->type == VAL_NIL || left->type == VAL_OBJECT ||
             right->type == VAL_OBJECT) &&
            (op == OP_EQ || op == OP_EXACT_EQ || op == OP_NE)) {
            int same = left->type == right->type &&
                       (left->type != VAL_OBJECT || left->obj == right->obj);
            *result = val_logic(op == OP_NE ? !same : same);
            return 0;
        }

        if (left->type == VAL_NUM && right->type == VAL_NUM) {
            double d = num_diff(left->num, right->num);
            if (isnan(d)) {   /* an overflow (1/0): every comparison false, <> as well (dBASE III) */
                *result = val_logic(0);
                return 0;
            }
            cmp = (d < 0) ? -1 : (d > 0) ? 1 : 0;
        } else if (left->type == VAL_CHAR && right->type == VAL_CHAR) {
            int mode = op == OP_EXACT_EQ ? STR_CMP_EXACT
                     : ctx->opts && !((set_options_t *)ctx->opts)->exact ? STR_CMP_PREFIX
                     : STR_CMP_SET_EXACT;
            cmp = str_compare(val_text(left), val_len(left), val_text(right), val_len(right), mode);
        } else if (left->type == VAL_DATE && right->type == VAL_DATE && val_dbase_widths() &&
                   (left->date <= 0 || right->date <= 0)) {
            /* dBASE III: a blank date beside a date makes every comparison
             * false (= and <> alike), two blanks every one true -- measured */
            *result = val_logic(left->date <= 0 && right->date <= 0);
            return 0;
        } else if (left->type == VAL_DATE && right->type == VAL_DATE) {
            int32_t d = left->date - right->date;
            cmp = (d < 0) ? -1 : (d > 0) ? 1 : 0;
        } else if (left->type == VAL_LOGIC && right->type == VAL_LOGIC) {
            cmp = left->logic - right->logic;
        } else {
            ctx->error = "Type mismatch in comparison"; return -1;
        }

        switch (op) {
        case OP_EQ:       case OP_EXACT_EQ: *result = val_logic(cmp == 0); break;
        case OP_NE:       *result = val_logic(cmp != 0); break;
        case OP_LT:       *result = val_logic(cmp < 0); break;
        case OP_GT:       *result = val_logic(cmp > 0); break;
        case OP_LE:       *result = val_logic(cmp <= 0); break;
        case OP_GE:       *result = val_logic(cmp >= 0); break;
        default: break;
        }
        return 0;
    }

    /* ---- Logical ---- */
    case OP_AND:
        if (left->type != VAL_LOGIC || right->type != VAL_LOGIC) {
            ctx->error = "Type mismatch in .AND."; return -1;
        }
        *result = val_logic(left->logic && right->logic);
        return 0;

    case OP_OR:
        if (left->type != VAL_LOGIC || right->type != VAL_LOGIC) {
            ctx->error = "Type mismatch in .OR."; return -1;
        }
        *result = val_logic(left->logic || right->logic);
        return 0;

    default:
        ctx->error = "Unknown binary operator";
        return -1;
    }
    return -1;
}

/* A value into a variable as it is (a GET's, at its picture's width) */
int ast_store_value(expr_ctx_t *ctx, const char *name, const value_t *val) {
    if (!ctx->vars || memvar_set(ctx->vars, name, val) != 0) {
        ctx->error = "Too many memory variables";
        return -1;
    }
    return 0;
}

/* An assignment's (x := e): a number as a variable holds it, dBASE's
 * widths in the interpreter (val_dbase_stored) */
int ast_store_raw;   /* a GET's set-block running: its := stores as ast_store_value */

int ast_store_name(expr_ctx_t *ctx, const char *name, const value_t *val) {
    value_t w;
    if (!ast_store_raw) {
        w = val_as_variable(val);
        val = &w;
    }
    if (!ctx->vars || memvar_set(ctx->vars, name, val) != 0) {
        ctx->error = "Too many memory variables";
        return -1;
    }
    return 0;
}

int ast_store_elem(expr_ctx_t *ctx, const char *name, const value_t *row_v,
                   const value_t *col_v, const value_t *val) {
    int row, col = -1, res;   /* col -1: no second index */
    if (row_v->type != VAL_NUM || (col_v && col_v->type != VAL_NUM)) {
        ctx->error = "Array index must be numeric";
        return -1;
    }
    row = (int)row_v->num;
    if (col_v) col = (int)col_v->num;
    res = memvar_set_elem(ctx->vars, name, row, col, val);
    if (res == 0) return 0;
    ctx->error = res == -2 ? "Array index out of bounds" : "Variable is not an array";
    return -1;
}

int ast_store_alias_field(expr_ctx_t *ctx, const char *alias, const char *field,
                          const value_t *val) {
    if (str_icmp(alias, "M") == 0 || str_icmp(alias, "MEMVAR") == 0) {   /* beside a LOCAL of the name, not it */
        int rc;
        memvar_locals_hidden++;
        rc = ast_store_name(ctx, field, val);
        memvar_locals_hidden--;
        return rc;
    }
    if (cmd_api_field_assign(str_icmp(alias, "FIELD") == 0 ? NULL : alias, field, val) != 0) {
        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Cannot assign %s->%s", alias, field);
        ctx->error = ctx->err_msg;
        return -1;
    }
    return 0;
}

/* The variable names a block body uses, other than its parameters */
static void free_names(const ast_node_t *n, const ast_node_t *blk, char (*out)[MEMVAR_NAMELEN], int *count) {
    int i;
    const char *name = NULL;
    if (!n) return;
    switch (n->type) {
    case AST_MEMVAR:       name = n->name; break;
    case AST_ARRAY_ACCESS: name = n->array.name;
                           free_names(n->array.index1, blk, out, count);
                           free_names(n->array.index2, blk, out, count); break;
    case AST_BINOP:        free_names(n->binop.left, blk, out, count);
                           free_names(n->binop.right, blk, out, count); break;
    case AST_UNOP:         free_names(n->unop.child, blk, out, count); break;
    case AST_FUNC_CALL:    for (i = 0; i < n->call.nargs; i++) free_names(n->call.args[i], blk, out, count); break;
    case AST_ASSIGN:       free_names(n->assign.target, blk, out, count);
                           free_names(n->assign.value, blk, out, count); break;
    case AST_INCDEC:       free_names(n->incdec.target, blk, out, count); break;
    case AST_ARRAY_LIT:    for (i = 0; i < n->list.n; i++) free_names(n->list.elems[i], blk, out, count); break;
    case AST_INDEX:        free_names(n->index.base, blk, out, count);
                           free_names(n->index.index, blk, out, count); break;
    case AST_SEND:         free_names(n->send.base, blk, out, count);
                           for (i = 0; i < n->send.nargs; i++) free_names(n->send.args[i], blk, out, count); break;
    case AST_MACRO:        free_names(n->macro.expr, blk, out, count); break;
    case AST_BLOCK:        for (i = 0; i < n->block.n; i++) free_names(n->block.exprs[i], blk, out, count); break;
    default: break;
    }
    if (name) {
        char u[MEMVAR_NAMELEN];
        str_copy(u, name, sizeof(u));
        str_upper(u);
        for (i = 0; i < blk->block.nparams; i++) if (strcmp(blk->block.params[i], u) == 0) return;
        for (i = 0; i < *count && i < MAX_BLOCK_CAPTURES; i++) if (strcmp(out[i], u) == 0) return;
        if (*count < MAX_BLOCK_CAPTURES) str_copy(out[*count], u, MEMVAR_NAMELEN);
        (*count)++;   /* past the table: counted, for the caller's refusal */
    }
}

/* s32-xbc collects the same names at compile time */
int ast_block_free_names(const ast_node_t *blk, char (*out)[MEMVAR_NAMELEN]) {
    int i, count = 0;
    for (i = 0; i < blk->block.n; i++) free_names(blk->block.exprs[i], blk, out, &count);
    return count;
}

static int make_block(expr_ctx_t *ctx, ast_node_t *body, int (*fn)(expr_ctx_t *, value_t *),
                      int nparams, const char *const *params, int nfree,
                      const char *const *names, value_t *result) {
    block_t *b;
    int i;
    if (nfree > MAX_BLOCK_CAPTURES) { ctx->error = "Too many variables in a code block"; return -1; }
    b = calloc(1, sizeof(block_t) + (size_t)nfree * sizeof(block_cap_t));
    if (!b) { ctx->error = "Out of memory"; return -1; }
    gc_register(b, GC_BLOCK, sizeof(block_t) + (size_t)nfree * sizeof(block_cap_t));
    b->nparams = nparams > MAX_BLOCK_PARAMS ? MAX_BLOCK_PARAMS : nparams;
    for (i = 0; i < b->nparams; i++) str_copy(b->params[i], params[i], MEMVAR_NAMELEN);
    for (i = 0; i < nfree; i++) {
        if (ctx->vars && memvar_find(ctx->vars, names[i], &b->cap[b->ncap].val) == 0) {
            if (memvar_local_here(ctx->vars, names[i])) {
                /* a LOCAL: the cell this call's blocks share for it */
                array_t *cell = memvar_capture_cell(ctx->vars, names[i], &b->cap[b->ncap].val);
                if (cell) {
                    b->cap[b->ncap].val = val_array(cell);
                    b->cap[b->ncap].shared = 1;
                }
            }
            str_copy(b->cap[b->ncap++].name, names[i], MEMVAR_NAMELEN);
        }
    }
    b->depth = ctx->vars ? ctx->vars->current_depth : 0;
    b->serial = memvar_frame_serial(b->depth);
    b->macro = memvar_locals_hidden > 0;
    b->body = body;
    b->fn = fn;
    *result = val_nil();
    result->type = VAL_BLOCK;
    result->block = b;
    return 0;
}

int ast_make_block(expr_ctx_t *ctx, int (*fn)(expr_ctx_t *, value_t *), int nparams,
                   const char *const *params, int nfree, const char *const *names,
                   value_t *result) {
    return make_block(ctx, NULL, fn, nparams, params, nfree, names, result);
}

/* PCOUNT() inside a block counts the block's arguments (the set/get idiom
 * {|x| if(PCount() == 0, var, var := x)} of CA's own code depends on it);
 * -1 when no block is being evaluated, and PCOUNT() is the function's */
#define BLOCK_CALL_MAX 128
static int block_call_nargs[BLOCK_CALL_MAX];
static int block_call_depth;

static int ast_eval_block_in(expr_ctx_t *ctx, const value_t *bv, value_t *args, int nargs, value_t *result);

int ast_block_pcount(void) {
    return block_call_depth > 0 ? block_call_nargs[block_call_depth - 1] : -1;
}

int ast_eval_block(expr_ctx_t *ctx, const value_t *bv, value_t *args, int nargs, value_t *result) {
    int rc;
    if ((rc = prog_stack_full()) != 0) {   /* a block that evaluates itself without end */
        const char *msg = prog_get_error_message();
        ctx->error = rc == -2 ? NULL : msg && msg[0] ? msg : "Call stack overflow";
        return -1;
    }
    if (block_call_depth < BLOCK_CALL_MAX) block_call_nargs[block_call_depth] = nargs;
    block_call_depth++;
    rc = ast_eval_block_in(ctx, bv, args, nargs, result);
    block_call_depth--;
    return rc;
}

static int ast_eval_block_in(expr_ctx_t *ctx, const value_t *bv, value_t *args, int nargs, value_t *result) {
    block_t *b;
    memvar_store_t *store = ctx->vars;
    value_t saved[MAX_BLOCK_PARAMS];
    int had[MAX_BLOCK_PARAMS];
    /* each captured variable's state for the evaluation: on the stack for
     * the usual few, from the heap past them (shadowed: a newer call's
     * LOCAL of the name, set aside, a root while the block runs) */
    value_t few_shadowed[16], *shadowed = few_shadowed;
    int few_flags[32], *bound = few_flags, *shadow = few_flags + 16;
    void *heap = NULL;
    int depth, i, rc = 0, alive;

    if (bv->type != VAL_BLOCK || !bv->block) { ctx->error = "EVAL requires a code block"; return -1; }
    b = bv->block;
    if (b->ncap > 16) {
        heap = calloc((size_t)b->ncap, sizeof(value_t) + 2 * sizeof(int));
        if (!heap) { ctx->error = "Out of memory"; return -1; }
        shadowed = heap;
        bound = (int *)(shadowed + b->ncap);
        shadow = bound + b->ncap;
        gc_push_roots(shadowed, b->ncap);
    }
    if (b->macro) memvar_locals_hidden++;
    depth = store->current_depth;
    store->current_depth = b->depth;   /* the maker's LOCALs, not the caller's */
    alive = memvar_frame_serial(b->depth) == b->serial;   /* its maker's call still running */
    for (i = 0; i < b->ncap; i++) {    /* a variable gone with its function */
        value_t probe;
        shadow[i] = 0;
        if (b->cap[i].shared) {
            /* the shared cell, once the call is gone: as a LOCAL here for
             * the evaluation, a newer call's LOCAL of the name set aside */
            bound[i] = !alive && b->cap[i].val.type == VAL_ARRAY && b->cap[i].val.array;
            if (bound[i]) {
                if (memvar_local_here(store, b->cap[i].name)) {
                    shadow[i] = 1;
                    memvar_find(store, b->cap[i].name, &shadowed[i]);
                }
                memvar_set_local(store, b->cap[i].name, &b->cap[i].val.array->el[0]);
            }
            continue;
        }
        bound[i] = memvar_find(store, b->cap[i].name, &probe) != 0;
        if (bound[i]) memvar_set(store, b->cap[i].name, &b->cap[i].val);
    }
    for (i = 0; i < b->nparams; i++) {
        value_t v = i < nargs ? (ast_store_raw ? args[i] : val_as_variable(&args[i])) : val_nil();   /* a GET's set-block: the value as the GET read it */
        had[i] = memvar_find(store, b->params[i], &saved[i]) == 0;
        memvar_set(store, b->params[i], &v);
    }
    *result = val_nil();
    if (b->fn) {
        rc = b->fn(ctx, result);
    } else {
        for (i = 0; i < b->body->block.n; i++) {
            store->current_depth = b->depth;
            if (ast_eval(b->body->block.exprs[i], ctx, result) != 0) { rc = -1; break; }
        }
    }
    store->current_depth = b->depth;
    for (i = b->nparams - 1; i >= 0; i--) {
        if (had[i]) memvar_set(store, b->params[i], &saved[i]);
        else memvar_release(store, b->params[i]);
    }
    for (i = 0; i < b->ncap; i++) {
        if (!bound[i]) continue;
        if (b->cap[i].shared) {   /* back into the cell the other blocks share */
            memvar_find(store, b->cap[i].name, &b->cap[i].val.array->el[0]);
            if (shadow[i]) memvar_set_local(store, b->cap[i].name, &shadowed[i]);
            else memvar_release(store, b->cap[i].name);
            continue;
        }
        /* keep what the block made of it */
        memvar_find(store, b->cap[i].name, &b->cap[i].val);
        memvar_release(store, b->cap[i].name);
    }
    store->current_depth = depth;
    if (b->macro) memvar_locals_hidden--;
    if (heap) {
        gc_pop_roots();
        free(heap);
    }
    return rc;
}

/* {|params| ...}: a block made of the tree.  Its own frame: its tables are
 * not in ast_eval's, which every level of an expression's recursion pays */
__attribute__((noinline))
static int eval_block_literal(const ast_node_t *node, expr_ctx_t *ctx, value_t *result) {
    const char *names[MAX_BLOCK_PARAMS];
    char frees[MAX_BLOCK_CAPTURES][MEMVAR_NAMELEN];
    const char *fp[MAX_BLOCK_CAPTURES];
    int i, nf;
    ast_node_t *copy;
    nf = ast_block_free_names(node, frees);
    if (nf > MAX_BLOCK_CAPTURES) { ctx->error = "Too many variables in a code block"; return -1; }
    if (!(copy = ast_clone(node))) { ctx->error = "Out of memory"; return -1; }
    for (i = 0; i < node->block.nparams; i++) names[i] = node->block.params[i];
    for (i = 0; i < nf; i++) fp[i] = frees[i];
    return make_block(ctx, copy, NULL, node->block.nparams, names, nf, fp, result);
}

int ast_make_array(expr_ctx_t *ctx, const value_t *vals, int n, value_t *result) {
    array_t *a = array_new(n);
    int i;
    if (!a) { ctx->error = "Out of memory"; return -1; }
    for (i = 0; i < n; i++) a->el[i] = vals[i];
    *result = val_array(a);
    return 0;
}

static value_t *index_ref(expr_ctx_t *ctx, const value_t *base, const value_t *index) {
    int i;
    if (base->type != VAL_ARRAY || !base->array) { ctx->error = "Value is not an array"; return NULL; }
    if (index->type != VAL_NUM) { ctx->error = "Array index must be numeric"; return NULL; }
    i = (int)index->num;
    if (i < 1 || i > base->array->len) { ctx->error = "Array index out of bounds"; return NULL; }
    return &base->array->el[i - 1];
}

int ast_eval_index(expr_ctx_t *ctx, const value_t *base, const value_t *index, value_t *result) {
    value_t *p = index_ref(ctx, base, index);
    if (!p) return -1;
    *result = *p;
    return 0;
}

int ast_store_index(expr_ctx_t *ctx, const value_t *base, const value_t *index, const value_t *val) {
    value_t *p = index_ref(ctx, base, index);
    if (!p) return -1;
    *p = *val;
    return 0;
}

static value_t *ivar_ref(expr_ctx_t *ctx, const value_t *base, const char *name) {
    value_t *p;
    if (base->type != VAL_OBJECT || !base->obj) {
        ctx->error = "Not an object";
        return NULL;
    }
    p = object_ivar(base->obj, name, 0);
    if (!p) {
        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "No exported variable: %s", name);
        ctx->error = ctx->err_msg;
    }
    return p;
}

int ast_eval_send(expr_ctx_t *ctx, const value_t *base, const char *name, value_t *args, int nargs,
                  int is_call, value_t *result) {
    return object_send(ctx, base, name, args, nargs, is_call, result);   /* getsys.c: the classes */
}

int ast_store_send(expr_ctx_t *ctx, const value_t *base, const char *name, const value_t *val) {
    value_t *p = ivar_ref(ctx, base, name);
    if (!p) return -1;
    *p = *val;
    return 0;
}

static int store_to(ast_node_t *t, expr_ctx_t *ctx, const value_t *row, const value_t *col,
                    const value_t *val) {
    switch (t->type) {
    case AST_INDEX:        return ast_store_index(ctx, row, col, val);
    case AST_SEND:         return ast_store_send(ctx, row, t->send.name, val);
    case AST_MEMVAR:
        if (t->no_locals) {   /* &name = x: the PRIVATE or PUBLIC, made if none */
            int rc;
            memvar_locals_hidden++;
            rc = ast_store_name(ctx, t->name, val);
            memvar_locals_hidden--;
            return rc;
        }
        return ast_store_name(ctx, t->name, val);
    case AST_FIELD:        return ast_store_alias_field(ctx, "FIELD", t->name, val);
    case AST_ALIAS_FIELD:  return ast_store_alias_field(ctx, t->alias_field.alias, t->alias_field.field, val);
    case AST_ARRAY_ACCESS: return ast_store_elem(ctx, t->array.name, row, col, val);
    default: ctx->error = "Invalid assignment target"; return -1;
    }
}

/* := op= ++ --: an element's indexes are evaluated once */
static int eval_store(ast_node_t *node, expr_ctx_t *ctx, value_t *result) {
    ast_node_t *t = node->type == AST_ASSIGN ? node->assign.target : node->incdec.target;
    value_t row, col, cur, rhs, nv;
    int has_col = 0;
    if (t->type == AST_ARRAY_ACCESS) {
        if (ast_eval(t->array.index1, ctx, &row) != 0) return -1;
        if (t->array.index2) {
            if (ast_eval(t->array.index2, ctx, &col) != 0) return -1;
            has_col = 1;
        }
    } else if (t->type == AST_INDEX) {   /* row: the array, col: the index */
        if (ast_eval(t->index.base, ctx, &row) != 0) return -1;
        if (ast_eval(t->index.index, ctx, &col) != 0) return -1;
        has_col = 1;
    } else if (t->type == AST_SEND) {   /* row: the object */
        if (ast_eval(t->send.base, ctx, &row) != 0) return -1;
    }
    if (node->type == AST_ASSIGN && node->assign.op == OP_NONE) {
        if (ast_eval(node->assign.value, ctx, &nv) != 0) return -1;
    } else {
        if (t->type == AST_ARRAY_ACCESS) {
            if (ast_eval_elem(ctx, t->array.name, &row, has_col ? &col : NULL, &cur) != 0) return -1;
        } else if (t->type == AST_INDEX) {
            if (ast_eval_index(ctx, &row, &col, &cur) != 0) return -1;
        } else if (t->type == AST_SEND) {
            if (ast_eval_send(ctx, &row, t->send.name, NULL, 0, 0, &cur) != 0) return -1;
        } else if (ast_eval(t, ctx, &cur) != 0) return -1;
        if (node->type == AST_ASSIGN) {
            if (ast_eval(node->assign.value, ctx, &rhs) != 0) return -1;
            if (ast_eval_binop(ctx, node->assign.op, &cur, &rhs, &nv) != 0) return -1;
        } else {
            value_t one = val_num_dec(1, 0, 0);
            if (ast_eval_binop(ctx, node->incdec.delta > 0 ? OP_ADD : OP_SUB, &cur, &one, &nv) != 0)
                return -1;
        }
    }
    if (store_to(t, ctx, &row, has_col ? &col : NULL, &nv) != 0) return -1;
    *result = (node->type == AST_INCDEC && !node->incdec.prefix) ? cur : nv;
    return 0;
}

int ast_eval(ast_node_t *node, expr_ctx_t *ctx, value_t *result) {
    if (!node) { ctx->error = "NULL AST node"; return -1; }

    switch (node->type) {

    case AST_LITERAL:
        *result = node->literal;
        return 0;

    case AST_FIELD:
        return ast_eval_field(ctx, node->name, result);

    case AST_MEMVAR:
    case AST_REF:
        if (node->no_locals) {
            int rc;
            memvar_locals_hidden++;
            rc = ast_eval_name(ctx, node->name, result);
            memvar_locals_hidden--;
            return rc;
        }
        return ast_eval_name(ctx, node->name, result);

    case AST_ALIAS_FIELD:
        return ast_eval_alias_field(ctx, node->alias_field.alias, node->alias_field.field, result);

    case AST_MACRO: {
        value_t text;
        if (ast_eval(node->macro.expr, ctx, &text) != 0) return -1;
        return ast_eval_macro_value(ctx, &text, result);
    }

    case AST_ARRAY_ACCESS: {
        value_t row_v, col_v;
        if (ast_eval(node->array.index1, ctx, &row_v) != 0) return -1;
        if (row_v.type != VAL_NUM) { ctx->error = "Array index must be numeric"; return -1; }
        if (node->array.index2) {
            if (ast_eval(node->array.index2, ctx, &col_v) != 0) return -1;
            return ast_eval_elem(ctx, node->array.name, &row_v, &col_v, result);
        }
        return ast_eval_elem(ctx, node->array.name, &row_v, NULL, result);
    }

    case AST_FUNC_CALL: {
        value_t *args = NULL;
        int i;
        int rc;

        /* IIF() takes one branch only (Clipper): the other is not evaluated */
        if (node->call.nargs == 3 &&
            (str_icmp(node->call.name, "IIF") == 0 || str_icmp(node->call.name, "IF") == 0)) {
            value_t cond;
            int truth;
            if (ast_eval(node->call.args[0], ctx, &cond) != 0) return -1;
            if (cond.type != VAL_LOGIC) {   /* a number was true unless 0, anything else false */
                ctx->error = "Not a Logical expression";
                return -1;
            }
            truth = cond.logic;
            return ast_eval(node->call.args[truth ? 1 : 2], ctx, result);
        }
        if (node->call.nargs > MAX_FUNC_ARGS) {
            ctx->error = "Too many function arguments";
            return -1;
        }
        if (node->call.nargs > 0) {
            args = (value_t *)calloc((size_t)node->call.nargs, sizeof(value_t));
            if (!args) {
                ctx->error = "Out of memory";
                return -1;
            }
            gc_push_roots(args, node->call.nargs);   /* a heap buffer the collector cannot see */
        }
        for (i = 0; i < node->call.nargs; i++) {
            if (ast_eval(node->call.args[i], ctx, &args[i]) != 0) {
                if (args) { gc_pop_roots(); free(args); }
                return -1;
            }
        }
        {
            const char *refs[MAX_FUNC_ARGS];
            int any = 0;
            for (i = 0; i < node->call.nargs; i++) {
                refs[i] = node->call.args[i]->type == AST_REF ? node->call.args[i]->name : NULL;
                if (refs[i]) any = 1;
            }
            rc = any ? func_call_refs(ctx, node->call.name, args, node->call.nargs, refs, result)
                     : func_call(ctx, node->call.name, args, node->call.nargs, result);
        }
        if (args) { gc_pop_roots(); free(args); }
        return rc;
    }

    case AST_UNOP: {
        value_t child;
        if (ast_eval(node->unop.child, ctx, &child) != 0) return -1;
        return ast_eval_unop(ctx, node->unop.op, &child, result);
    }

    case AST_BINOP: {
        value_t left, right;
        if (ast_eval(node->binop.left, ctx, &left) != 0) return -1;
        /* .AND. / .OR. decide on the left alone when they can: the right
         * side is not evaluated (Clipper; DBU tests a Get's type before
         * taking LEN() of its value) */
        if (left.type == VAL_LOGIC &&
            ((node->binop.op == OP_AND && !left.logic) || (node->binop.op == OP_OR && left.logic))) {
            *result = left;
            return 0;
        }
        if (ast_eval(node->binop.right, ctx, &right) != 0) return -1;
        return ast_eval_binop(ctx, node->binop.op, &left, &right, result);
    }

    case AST_ASSIGN:
    case AST_INCDEC:
        return eval_store(node, ctx, result);

    case AST_ARRAY_LIT: {
        value_t *vals = NULL;
        int i, rc;
        if (node->list.n > 0) {
            vals = calloc((size_t)node->list.n, sizeof(value_t));
            if (!vals) { ctx->error = "Out of memory"; return -1; }
            gc_push_roots(vals, node->list.n);
        }
        for (i = 0; i < node->list.n; i++) {
            if (ast_eval(node->list.elems[i], ctx, &vals[i]) != 0) { if (vals) gc_pop_roots(); free(vals); return -1; }
            vals[i] = val_as_variable(&vals[i]);   /* (an element is held as a variable holds it) */
        }
        rc = ast_make_array(ctx, vals, node->list.n, result);
        if (vals) gc_pop_roots();
        free(vals);
        return rc;
    }

    case AST_BLOCK:
        return eval_block_literal(node, ctx, result);

    case AST_INDEX: {
        value_t base, idx;
        if (ast_eval(node->index.base, ctx, &base) != 0) return -1;
        if (ast_eval(node->index.index, ctx, &idx) != 0) return -1;
        return ast_eval_index(ctx, &base, &idx, result);
    }

    case AST_SEND: {   /* the arguments off the stack, as AST_FUNC_CALL keeps them */
        value_t base;
        value_t *args = NULL;
        int i, rc;
        if (node->send.nargs > MAX_FUNC_ARGS) { ctx->error = "Too many function arguments"; return -1; }
        if (ast_eval(node->send.base, ctx, &base) != 0) return -1;
        if (node->send.nargs > 0) {
            args = calloc((size_t)node->send.nargs, sizeof(value_t));
            if (!args) { ctx->error = "Out of memory"; return -1; }
            gc_push_roots(args, node->send.nargs);
        }
        for (i = 0; i < node->send.nargs; i++) {
            if (ast_eval(node->send.args[i], ctx, &args[i]) != 0) { if (args) gc_pop_roots(); free(args); return -1; }
        }
        rc = ast_eval_send(ctx, &base, node->send.name, args, node->send.nargs, node->send.is_call, result);
        if (args) gc_pop_roots();
        free(args);
        return rc;
    }

    } /* end switch(node->type) */

    ctx->error = "Unknown AST node type";
    return -1;
}

/* ----------------------------------------------------------------
 *  Compiled-expression cache, keyed by the expression text.
 *
 *  Every statement re-parsed its expressions on every execution (the
 *  evaluating parser in expr.c, or compile-eval-free here).  The tree for a
 *  given text is the same each time except in two cases, both handled: a
 *  macro (&) expands at compile time, so such text is never cached (2.1);
 *  name(...) is an array or a call according to what exists at compile time
 *  (2.2), so the cache is dropped whenever memvar_array_gen moves.  Trees are
 *  not written during evaluation, so one tree serves every context.
 * ---------------------------------------------------------------- */
#define AST_CACHE_SIZE 1024
typedef struct { char *text; ast_node_t *ast; int consumed; } ast_cache_entry_t;
static ast_cache_entry_t ast_cache[AST_CACHE_SIZE];
static unsigned ast_cache_gen;

static unsigned ast_text_hash(const char *s) {
    unsigned h = 2166136261u;
    while (*s) { h ^= (unsigned char)*s++; h *= 16777619u; }
    return h;
}

static void ast_cache_flush(void) {
    int i;
    for (i = 0; i < AST_CACHE_SIZE; i++) {
        if (ast_cache[i].text) { free(ast_cache[i].text); ast_free(ast_cache[i].ast); ast_cache[i].text = NULL; ast_cache[i].ast = NULL; }
    }
}

/* The tree for `text` (the whole string, or a leading expression of it when
 * adv), compiling on a miss.  NULL: not cacheable or does not compile; the
 * caller falls back to the parser that reports the error. */
static ast_node_t *ast_cached(const char *text, memvar_store_t *store, int adv, int *consumed) {
    ast_cache_entry_t *e;
    if (strchr(text, '&')) return NULL;
    if (ast_cache_gen != memvar_array_gen) { ast_cache_flush(); ast_cache_gen = memvar_array_gen; }
    e = &ast_cache[ast_text_hash(text) & (AST_CACHE_SIZE - 1)];
    if (e->text && strcmp(e->text, text) == 0 && (adv ? e->consumed >= 0 : e->consumed < 0)) {
        if (consumed) *consumed = e->consumed;
        return e->ast;
    }
    {
        const char *error;
        ast_node_t *ast;
        int used = -1;
        if (adv) {
            const char *pp = text;
            ast = ast_compile_adv(&pp, store, &error);
            used = (int)(pp - text);
        } else {
            ast = ast_compile(text, store, &error);
        }
        if (!ast) return NULL;
        if (e->text) { free(e->text); ast_free(e->ast); }
        e->text = strdup(text);
        if (!e->text) { ast_free(ast); e->ast = NULL; return NULL; }
        e->ast = ast;
        e->consumed = used;
        if (consumed) *consumed = used;
        return ast;
    }
}

/* Text with a macro in it: the lexer expands &name from the variables as
 * it reads, so the tree depends on their values -- compiled afresh each
 * time and never cached.  (These used to fall back to expr.c's evaluator,
 * which knows no M->, arrays or blocks: DBU's &el[M->page] failed.) */
static int ast_eval_macro_text(const char *expr, expr_ctx_t *ctx, value_t *result) {
    const char *error;
    ast_node_t *ast = ast_compile(expr, ctx->vars, &error);
    int rc;
    if (!ast) return expr_eval_str(ctx, expr, result);
    rc = ast_eval(ast, ctx, result);
    ast_free(ast);
    return rc;
}

/* &(expr) once expr is a value: the string compiled and evaluated (the
 * interpreter's AST_MACRO and the compiled program both come here) */
int ast_eval_macro_value(expr_ctx_t *ctx, const value_t *text, value_t *result) {
    int rc;
    if (text->type != VAL_CHAR) { ctx->error = "Macro expression must be a string"; return -1; }
    memvar_locals_hidden++;   /* compiled at run time: the LOCALs are the compiler's */
    rc = ast_eval_dynamic(val_text(text), ctx, result);
    memvar_locals_hidden--;
    return rc;
}

int ast_eval_dynamic(const char *expr, expr_ctx_t *ctx, value_t *result) {
    ast_node_t *ast = ast_cached(expr, ctx->vars, 0, NULL);
    if (!ast && strchr(expr, '&')) return ast_eval_macro_text(expr, ctx, result);
    if (!ast) return expr_eval_str(ctx, expr, result);
    return ast_eval(ast, ctx, result);
}

/* Evaluate the expression at *pp and advance *pp past it, like expr_eval(). */
int ast_eval_adv(expr_ctx_t *ctx, const char **pp, value_t *result) {
    int used = 0;
    ast_node_t *ast = ast_cached(*pp, ctx->vars, 1, &used);
    int rc;
    if (!ast && strchr(*pp, '&')) {
        const char *error, *q = *pp;
        ast = ast_compile_adv(&q, ctx->vars, &error);
        if (!ast) return expr_eval(ctx, pp, result);
        ctx->error = NULL;
        *result = val_nil();
        rc = ast_eval(ast, ctx, result);
        ast_free(ast);
        *pp = q;
        return rc;
    }
    if (!ast) return expr_eval(ctx, pp, result);
    ctx->error = NULL;
    *result = val_nil();
    rc = ast_eval(ast, ctx, result);
    *pp += used;
    return rc;
}

/* ---- Argument errors, as Clipper's error system has them ----
 *
 * An operator given the wrong types is Clipper's argument error: the
 * operands are the error's args, the operator its operation, each its
 * own BASE subcode, and the operation can take a substitute -- the error
 * handler runs at the point of failure and a value it returns is the
 * result (prog_error_substitute; a zero divisor works the same way).
 * The operator's name and subcode, as Harbour reports them. */
static void op_class(ast_op_t op, int unary, const char **name, int *sub) {
    *name = "";
    *sub = 0;
    switch (op) {
    case OP_ADD:      *name = "+"; *sub = 1081; break;
    case OP_SUB:      *name = "-"; *sub = 1082; break;
    case OP_MUL:      *name = "*"; *sub = 1083; break;
    case OP_DIV:      *name = "/"; *sub = 1084; break;
    case OP_MOD:      *name = "%"; *sub = 1085; break;
    case OP_POWER:    *name = "^"; *sub = 1088; break;
    case OP_EXACT_EQ: *name = "=="; *sub = 1070; break;
    case OP_EQ:       *name = "="; *sub = 1071; break;
    case OP_NE:       *name = "<>"; *sub = 1072; break;
    case OP_LT:       *name = "<"; *sub = 1073; break;
    case OP_LE:       *name = "<="; *sub = 1074; break;
    case OP_GT:       *name = ">"; *sub = 1075; break;
    case OP_GE:       *name = ">="; *sub = 1076; break;
    case OP_SUBSTR:   *name = "$"; *sub = 1109; break;
    case OP_NOT:      *name = ".NOT."; *sub = 1077; break;
    case OP_AND:      *name = ".AND."; *sub = 1078; break;
    case OP_OR:       *name = ".OR."; *sub = 1079; break;
    case OP_NEGATE:   *name = "-"; *sub = 1080; break;
    default: break;
    }
    (void)unary;
}

/* An operand-type complaint (not a zero divisor, which substitutes on
 * its own, nor an overflow) */
static int arg_error_text(const char *e) {
    return e && (strncmp(e, "Type mismatch in ", 17) == 0 || strstr(e, " requires ") != NULL);
}

static int op_arg_error(expr_ctx_t *ctx, ast_op_t op, int unary, const value_t *a, int n,
                        value_t *result) {
    const char *name;
    int sub;
    value_t ops[2];
    if (!arg_error_text(ctx->error)) return -1;
    op_class(op, unary, &name, &sub);
    ops[0] = a[0];
    if (n > 1) ops[1] = a[1];
    prog_error_args(ops, n, name, sub, ctx->error);
    if (prog_error_substitute(ctx, ERR_TYPE_MISMATCH, ctx->error, result)) {
        ctx->error = NULL;
        return 0;
    }
    return -1;
}

int ast_eval_binop(expr_ctx_t *ctx, ast_op_t op, const value_t *left, const value_t *right,
                   value_t *result) {
    value_t ops[2];
    if (binop_core(ctx, op, left, right, result) == 0) return 0;
    ops[0] = *left;
    ops[1] = *right;
    return op_arg_error(ctx, op, 0, ops, 2, result);
}

int ast_eval_unop(expr_ctx_t *ctx, ast_op_t op, const value_t *child, value_t *result) {
    if (unop_core(ctx, op, child, result) == 0) return 0;
    return op_arg_error(ctx, op, 1, child, 1, result);
}
