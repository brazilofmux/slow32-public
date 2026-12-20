/* Declarations (C11 6.7, 6.9), as the C manual's chapter 7 found them.
 * A declarator nested past the shapes the parser knew -- a pointer to a
 * function returning a pointer to a function, a pointer to a pointer to
 * an array -- was refused at file scope, in a block and in a typedef,
 * and as a parameter or member it lost its second parameter list, so
 * cb(1)(9) passed the int 9 to a double.  An array of function pointers
 * could not be a member, (*p)[*] not a parameter, an array typedef have
 * two dimensions (typedef int M[2][3]), an array of an array typedef had
 * pointers for rows, a union member int m[2][3] had no row width, and
 * static int a; int a; made a external, where it is refused.  A union's
 * initializer stopped at a second designator, and struct inner; as a
 * member took inner's members (Microsoft's extension) where C declares
 * nothing.  A zero-size member array, GNU C's, took a byte or more, and
 * sizeof of an array declared with no size was taken.  A static const
 * local was in writable data.  Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

static double halve(double x) { return x / 2; }
static double triple(double x) { return x * 3; }
static double (*pick(int n))(double) { return n ? triple : halve; }
static int one(void) { return 1; }
static int two(void) { return 2; }

double (*(*gfp)(int))(double) = pick;
typedef double (*(*picker_t)(int))(double);
struct ops {
    double (*(*mm)(int))(double);
    int (*f[2])(void);
};
static double use(double (*(*cb)(int))(double), int n) { return cb(n)(9); }
static double (*(*again(void))(int))(double) { return pick; }

static int grid[2][3] = { { 1, 2, 3 }, { 4, 5, 6 } };
static int (*rowp)[3] = grid;
int (**app)[3] = &rowp;
static int total(int n, int (*rows)[*]);
static int total(int n, int (*rows)[3]) { return rows[n - 1][2]; }

typedef int M[2][3];
typedef int V[3];
typedef V W[2];
union un { int m[2][3]; M t; int raw; };
static M gm = { { 1, 2, 3 }, { 4, 5, 6 } };
static int msum(M m) { return m[1][2] + m[0][1]; }

static int linked;
extern int linked;

union u2 { int n; char c; };
static union u2 ug = { .c = 1, .n = 7 };
struct inner { int x; };
struct outer { struct inner; int y; };      /* declares nothing but y */
struct hdr { int len; char data[0]; };
enum { SHADE = 4 };
static int shade(void) { int SHADE = 2; return SHADE; }
static int shade2(void) { enum { SHADE = 6 }; return SHADE; }

/* const ones in read-only data, the rest writable: a store into one
 * misplaced would fault */
static int tables(int i)
{
    static const int tab[] = { 10, 20, 30 };
    static const char *names[] = { "a", "b" };
    static const int k = 4, *pk = &k;
    names[1] = "B";
    pk = tab;
    return tab[i] + k + *pk + names[1][0];
}

int main(void)
{
    double (*(*lfp)(int))(double) = pick;
    picker_t tp = again();
    struct ops o = { pick, { one, two } };
    W w = { { 0 }, { 7, 8, 9 } };
    M lm;
    union un u;
    check(gfp(0)(8) == 4 && lfp(1)(2) == 6 && tp(0)(1) == 0.5, 1);
    check(use(pick, 1) == 27 && o.mm(0)(5) == 2.5, 2);
    check(o.f[1]() == 2 && o.f[0]() == 1 && sizeof o == 12, 3);
    check((*app)[1][2] == 6 && total(2, grid) == 6, 4);
    lm[1][2] = 5;
    check(lm[1][2] == 5 && sizeof lm == 24 && msum(gm) == 8, 5);
    check(w[1][1] == 8 && sizeof w == 24, 6);
    u.m[1][0] = 11;
    check(u.t[1][0] == 11 && sizeof u.m[1] == 12, 7);
    linked = 3;
    check(linked == 3, 8);
    {
        union u2 ul = { .c = 1, .n = 9 };
        check(ug.n == 7 && ul.n == 9, 9);
    }
    check(shade() == 2 && shade2() == 6 && SHADE == 4, 10);
    check(sizeof(struct outer) == 4, 11);
    check(sizeof(struct hdr) == 4 && sizeof gm[0] == 12, 12);
    check(tables(2) == 30 + 4 + 10 + 'B', 13);
    return fails;
}
