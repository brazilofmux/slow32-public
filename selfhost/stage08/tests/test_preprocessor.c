/* The preprocessor (C11 6.10), as the C manual's chapter 4 found it:
 * each macro in #if was evaluated as a parenthesized operand of its
 * own (SUM * 2 was 6 with SUM 1 + 2; 1 PLUS 1 and G(3), G being F,
 * were refused), #if took no wide or multi-character constants, a '#'
 * in the middle of a line in a skipped group was a directive and an
 * apostrophe there ran on past its line, a name before a '.' had a
 * space put after it (xstr(NAME.h) was "name .h"), and sizeof of a
 * compound literal was the pointer's, its rows the ones written; and
 * a body of '-' alone was the number 0.
 * Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

#define PLUS +
#define EMPTY
#define LP (
#define SUM 1 + 2
#define F(x) x
#define G F
#define MINUS -
#define xstr(s) str(s)
#define str(s) #s
#define COUNT(...) (sizeof((int[]){0, __VA_ARGS__}) / sizeof(int) - 1)

static int r1, r2, r3, r4, r5, r6, r7, r8, r9;
#if SUM * 2 == 5
static int sum_ok = 1;
#else
static int sum_ok = 0;
#endif
#if 1 PLUS 1 == 2
static int plus_ok = 1;
#endif
#if EMPTY 1 && LP 1 ) == 1 && G(3) == 3 && F(SUM) * 2 == 5
static int expand_ok = 1;
#endif
#if L'a' > -1 || 'ab' != 0x6162 || '\377' >= 0 || L'\xff' != 255
static int wide_ok = 0;
#else
static int wide_ok = 1;
#endif
#if 0 && 1 / 0 || 1 || 1 % 0
static int dead_ok = 1;
#endif
#if 0
  it's a skipped group; the apostrophe does not end it
x # else
static int mid_hash = 1;
#endif
#if defined(SUM) && defined F && !defined(NOPE) && !NOPE
static int defined_ok = 1;
#endif

int main(void)
{
    int (*p)[3];
    r1 = sum_ok;
    r2 = plus_ok;
    r3 = expand_ok;
    r4 = wide_ok;
    r5 = dead_ok;
    r6 = defined_ok;
    check(r1 && r2 && r3, 1);
    check(r4, 2);
    check(r5 && r6, 3);
    r7 = sizeof xstr(PLUS.h);
    check(r7 == 4 && xstr(PLUS.h)[1] == '.' && xstr(F(G).h)[1] == '.', 4);
    check(COUNT() == 0 && COUNT(4, 5, 6) == 3, 5);
    check(sizeof (int[2][3]){{1}} == 24 && sizeof (int[]){1, 2} == 8, 6);
    p = (int[2][3]){{4}};
    r8 = p[0][0];
    r9 = p[1][2];
    check(r8 == 4 && r9 == 0, 7);
    check(MINUS r8 == -4 && 9 MINUS 2 == 7, 8);
    return fails;
}
