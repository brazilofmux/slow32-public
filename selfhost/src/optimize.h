/* optimize.h -- AST optimization passes for stage04 compiler
 *
 * Phase 12: constant folding, dead code elimination, strength reduction.
 * Runs between parse and codegen on the AST.
 * Compiled by stage03 s32-cc.
 */

/* --- Helpers --- */

static int opt_is_pow2(int v) {
    int shift;
    if (v <= 0) return -1;
    shift = 0;
    while (shift < 31) {
        if (v == (1 << shift)) return shift;
        shift = shift + 1;
    }
    return -1;
}

/* dst becomes src, every field of it, in dst's place in its list */
static void opt_copy_node(Node *dst, Node *src) {
    Node *next;
    next = dst->next;
    memcpy(dst, src, sizeof(Node));
    dst->next = next;
}

/* The type of a constant folded from n: n's own where it is unsigned int,
 * int otherwise (a comparison's, and what was left before) -- (double)(1u -
 * 2u) was -1.0, the constant having become an int on the way to the cast
 * (selfhost ISSUES-150). */
static int opt_const_ty(Node *n) {
    if (n->ty & TY_PTR_MASK) return TY_INT;
    if (ty_size(n->ty) == 4 && (n->ty & TY_UNSIGNED) && !ty_is_fp(n->ty)) return n->ty;
    return TY_INT;
}

/* A condition known from the low word: a constant of 32 bits.  A 64-bit
 * one keeps its high word elsewhere, and `if (0x100000000LL)` was taken
 * for if (0). */
static int opt_is_const(Node *n) {
    return n && n->kind == ND_NUM && !ty_is_llong(n->ty);
}

/* Does statement s hold a label anywhere inside it?  A block walk that
 * skips what follows a terminator must not skip one: goto in; { in: ... }
 * dropped the block with its label, then every statement after it, and
 * left the function empty (6.8.6.1: a goto may jump into a block).  Nor
 * may an if (0) with one inside be dropped (optimize.h). */
static int nd_has_label(Node *s) {
    Node *c;
    if (!s) return 0;
    if (s->kind == ND_LABEL || s->kind == ND_CASE || s->kind == ND_DEFAULT) return 1;
    if (s->kind == ND_BLOCK) {
        c = s->body;
        while (c) {
            if (nd_has_label(c)) return 1;
            c = c->next;
        }
        return 0;
    }
    if (s->kind == ND_EXPR_STMT || s->kind == ND_RETURN) return 0;
    return nd_has_label(s->body) || nd_has_label(s->els);
}

/* --- Constant Folding --- */

static void opt_fold(Node *n) {
    int lv;
    int rv;
    int result;
    int shift;
    Node *tmp;

    /* A list -- a block's statements, a call's arguments -- is walked,
     * not recursed along: a frame an element put a switch of 65,472
     * cases and a macro's call of 65,024 arguments past the compiler's
     * stack (selfhost ISSUES-145).  A node is folded apart from its
     * siblings, so the order is free.  Folding skips 64-bit expressions
     * (ND_NUM has only a 32-bit val), and one ends the list's, as it
     * always has. */
    for (; n && !ty_is_llong(n->ty); n = n->next) {
        /* Recurse into children first (post-order) */
        opt_fold(n->lhs);
        opt_fold(n->rhs);
        opt_fold(n->cond);
        opt_fold(n->body);
        opt_fold(n->init);
        opt_fold(n->step);
        opt_fold(n->els);
        opt_fold(n->args);

        /* Fold unary on constant */
        if (n->kind == ND_UNARY && opt_is_const(n->lhs)) {
            lv = n->lhs->val;
            if (n->op == TK_MINUS) {
                n->kind = ND_NUM;
                n->val = 0 - lv;
                n->ty = opt_const_ty(n);
                n->lhs = NULL;
                continue;
            }
            if (n->op == TK_BANG) {
                n->kind = ND_NUM;
                n->val = (lv == 0) ? 1 : 0;
                n->ty = TY_INT;
                n->lhs = NULL;
                continue;
            }
            if (n->op == TK_TILDE) {
                n->kind = ND_NUM;
                n->val = ~lv;
                n->ty = opt_const_ty(n);
                n->lhs = NULL;
                continue;
            }
        }

        /* Fold binary on two constants */
        if (n->kind == ND_BINOP && n->lhs && n->rhs &&
            n->lhs->kind == ND_NUM && n->rhs->kind == ND_NUM) {
            /* Compare result type is int, so the llong skip above does not
             * fire.  Folding 2147483648 > -1 in 32 bits treats the left as
             * INT_MIN and yields 0. */
            if (ty_is_llong(n->lhs->ty) || ty_is_llong(n->rhs->ty)) continue;
            lv = n->lhs->val;
            rv = n->rhs->val;
            result = 0;

            /* Skip folding ops that differ between signed/unsigned */
            if ((n->ty & TY_UNSIGNED) || (n->attr & AT_UCMP)) {
                if (n->op == TK_LT || n->op == TK_GT ||
                    n->op == TK_LE || n->op == TK_GE ||
                    n->op == TK_SLASH || n->op == TK_PERCENT ||
                    n->op == TK_RSHIFT) continue;
            }

            if (n->op == TK_PLUS)    { result = lv + rv; }
            else if (n->op == TK_MINUS)   { result = lv - rv; }
            else if (n->op == TK_STAR)    { result = lv * rv; }
            else if (n->op == TK_SLASH)   { if (rv == 0) continue; result = lv / rv; }
            else if (n->op == TK_PERCENT) { if (rv == 0) continue; result = lv % rv; }
            else if (n->op == TK_AMP)     { result = lv & rv; }
            else if (n->op == TK_PIPE)    { result = lv | rv; }
            else if (n->op == TK_CARET)   { result = lv ^ rv; }
            else if (n->op == TK_LSHIFT)  { result = lv << rv; }
            else if (n->op == TK_RSHIFT)  { result = lv >> rv; }
            else if (n->op == TK_EQ)      { result = (lv == rv) ? 1 : 0; }
            else if (n->op == TK_NE)      { result = (lv != rv) ? 1 : 0; }
            else if (n->op == TK_LT)      { result = (lv < rv) ? 1 : 0; }
            else if (n->op == TK_GT)      { result = (lv > rv) ? 1 : 0; }
            else if (n->op == TK_LE)      { result = (lv <= rv) ? 1 : 0; }
            else if (n->op == TK_GE)      { result = (lv >= rv) ? 1 : 0; }
            else if (n->op == TK_LAND)    { result = (lv && rv) ? 1 : 0; }
            else if (n->op == TK_LOR)     { result = (lv || rv) ? 1 : 0; }
            else { continue; }

            n->kind = ND_NUM;
            n->val = result;
            n->ty = opt_const_ty(n);
            n->op = 0;
            n->lhs = NULL;
            n->rhs = NULL;
            continue;
        }

        /* Strength reduction: multiply by power-of-2 → left shift.  Integer
         * multiplies only: a double times the int literal 2 became d << 1,
         * which the lowering made a divide, and d * 2 returned d. */
        if (n->kind == ND_BINOP && n->op == TK_STAR && !ty_is_fp(n->ty) &&
            n->lhs && n->rhs && !ty_is_fp(n->lhs->ty) && !ty_is_fp(n->rhs->ty)) {
            /* rhs is constant power-of-2 */
            if (n->rhs && n->rhs->kind == ND_NUM) {
                shift = opt_is_pow2(n->rhs->val);
                if (shift > 0) {
                    n->op = TK_LSHIFT;
                    n->rhs->val = shift;
                    n->rhs->attr = n->rhs->attr & ~AT_ICX;   /* no longer sema's value */
                    continue;
                }
            }
            /* lhs is constant power-of-2: swap so constant is on rhs */
            if (n->lhs && n->lhs->kind == ND_NUM) {
                shift = opt_is_pow2(n->lhs->val);
                if (shift > 0) {
                    tmp = n->lhs;
                    n->lhs = n->rhs;
                    n->rhs = tmp;
                    n->op = TK_LSHIFT;
                    n->rhs->val = shift;
                    n->rhs->attr = n->rhs->attr & ~AT_ICX;
                    continue;
                }
            }
        }
    }
}

/* --- Dead Code Elimination --- */

static void opt_dce(Node *n) {
    Node *empty;

    /* a list walked, not recursed along, as opt_fold's is */
    for (; n; n = n->next) {
        /* Recurse into children */
        opt_dce(n->lhs);
        opt_dce(n->rhs);
        opt_dce(n->cond);
        opt_dce(n->body);
        opt_dce(n->init);
        opt_dce(n->step);
        opt_dce(n->els);
        opt_dce(n->args);

        /* if(0) body → empty block; if(0) A else B → B */
        if (n->kind == ND_IF && opt_is_const(n->cond) &&
            !nd_has_label(n->cond->val == 0 ? n->body : n->els)) {
            if (n->cond->val == 0) {
                if (n->els) {
                    opt_copy_node(n, n->els);
                } else {
                    empty = nd_block(NULL);
                    opt_copy_node(n, empty);
                }
                continue;
            } else {
                /* if(nonzero) A else B → A */
                opt_copy_node(n, n->body);
                continue;
            }
        }

        /* while(0) body → empty block */
        if (n->kind == ND_WHILE && opt_is_const(n->cond)) {
            if (n->cond->val == 0 && !nd_has_label(n->body)) {
                empty = nd_block(NULL);
                opt_copy_node(n, empty);
                continue;
            }
        }
    }
}

/* --- Entry point --- */

static void optimize(Node *prog) {
    Node *fn;
    fn = prog->body;
    while (fn) {
        if (fn->kind == ND_FUNC) {
            opt_fold(fn->body);
            opt_dce(fn->body);
        }
        fn = fn->next;
    }
}
