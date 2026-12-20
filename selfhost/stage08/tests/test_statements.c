/* Statements (C11 6.8), as the C manual's chapter 8 found them: the
 * controlling expression of a switch promoted and its case values
 * converted to that type, fall-through, Duff's device, a jump out of a
 * VLA's scope, continue in do-while going to the test, the scopes of
 * for and switch, and return converting its value to the function's
 * type.  stage08 and clang agreed on all of it; the chapter's defects
 * were diagnostics (selfhost ISSUES-134).  Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

struct pt { int x, y; char tag[9]; };

static int uc(unsigned char c)
{
    switch (c) { case 300: return 1; case 44: return 2; case 255: return 3; }
    return 0;
}
static int sc(signed char c) { switch (c) { case -1: return 1; case 255: return 2; } return 0; }
static int un(unsigned u) { switch (u) { case -1: return 1; case 0x80000000: return 2; } return 0; }
static int ll(long long v)
{
    switch (v) { case 0x100000001LL: return 1; case 1: return 2; case -1: return 3; }
    return 0;
}
static int fall(int x)
{
    int r = 0;
    switch (x) {
    case 0: r += 1;
    case 1: r += 10; break;
    default: r += 100;
    case 2: r += 1000;
    }
    return r;
}
static int duff(int n)
{
    int c = 0, k = (n + 3) / 4;
    switch (n % 4) {
    case 0: do { c++;
    case 3: c++;
    case 2: c++;
    case 1: c++;
            } while (--k > 0);
    }
    return c;
}
static int vla(int n)
{
    int s = 0;
    for (int i = 0; i < n; i++) {
        int v[i + 1];
        v[i] = i;
        s += v[i] + (int)sizeof v;
        if (i == 2) goto out;
    }
out:
    return s;
}
static int dowc(void)
{
    int i = 0, s = 0;
    do { i++; if (i % 2) continue; s += i; } while (i < 6);
    return s;
}
static int sw_scope(int x) { switch (x) { int y; case 1: y = 5; return y; default: return -1; } }
static int forsc(void) { int i = 100; for (int i = 0; i < 3; i++) { int i = 7; (void)i; } return i; }
static int trunc_ret(double d) { return d; }
static unsigned char narrow(int v) { return v; }
static _Bool truth(double d) { return d; }
static long long big(unsigned u) { return u; }
static struct pt mk(int a) { struct pt p = { a, a * 2, "tagged" }; return p; }
static int count_fp(void)
{
    int n = 0;
    double d = 1.0;
    while (d) { d /= 2; n++; if (n > 2000) break; }
    return n;
}
static int dangling(int a, int b) { int r = 0; if (a) if (b) r = 1; else r = 2; return r; }
static int wrap(void) { unsigned char c; int n = 0; for (c = 250; c != 4; c++) n++; return n; }

int main(void)
{
    struct pt p = mk(3);
    check(uc(44) == 2 && uc(300 & 255) == 2 && uc(255) == 3, 1);
    check(sc(-1) == 1 && un(0xffffffffu) == 1 && un(0x80000000u) == 2, 2);
    check(ll(0x100000001LL) == 1 && ll(1) == 2 && ll(-1) == 3, 3);
    check(fall(0) == 11 && fall(1) == 10 && fall(5) == 1100 && fall(2) == 1000, 4);
    check(duff(7) == 7 && duff(8) == 8 && duff(1) == 1, 5);
    check(vla(5) == 27 && dowc() == 12 && sw_scope(1) == 5 && forsc() == 100, 6);
    check(trunc_ret(-2.9) == -2 && narrow(511) == 255 && truth(0.25) == 1, 7);
    check(big(0xffffffffu) == 4294967295LL && p.y == 6 && p.tag[5] == 'd', 8);
    check(count_fp() == 1075 && dangling(1, 0) == 2 && dangling(0, 1) == 0, 9);
    check(wrap() == 10, 10);
    return fails;
}
