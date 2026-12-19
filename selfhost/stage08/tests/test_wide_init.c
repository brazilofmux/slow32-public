/* A string literal initializing an array of char16_t, char32_t or
 * wchar_t (6.7.9p14-15): the array has one element a code unit, the
 * null included.  It had one a BYTE, less one -- u"ab" made six
 * char16_t, L"ab" twelve wchar_t -- and a local one was filled a byte
 * an element, so L"ab" gave 'a', 0, 0.  The same in a member, a
 * static local, a compound literal and braces.  With them: a
 * brace-elided array of char * in a structure, { "a", "bc", 7 }, was
 * refused (its strings taken as a char array's), and so was an
 * unsized local array of char rows, char m[][4] = { "ab", "c" }. */
#include <uchar.h>
#include <wchar.h>

struct P { char *p[2]; int n; };
struct P gp = { "a", "bc", 7 };
struct W { wchar_t w[4]; char16_t h[3]; char c[3]; };
struct W gw = { L"xy", u"z", "q" };
struct W gwb = { { L"xy" }, { u"z" }, { "q" } };
wchar_t g1[] = L"ab";
char16_t g2[4] = u"ab";
char32_t g3[] = { U"\U0001F600" };
char16_t g4[] = u"\U0001F600";
static char16_t gm[2][3] = { u"ab", u"c" };

static int same(const void *a, const void *b, int n) {
    const unsigned char *x = a;
    const unsigned char *y = b;
    int i;
    for (i = 0; i < n; i++)
        if (x[i] != y[i]) return 0;
    return 1;
}

static int check_w(const struct W *s) {
    return s->w[0] == 'x' && s->w[1] == 'y' && s->w[2] == 0 && s->w[3] == 0 &&
           s->h[0] == 'z' && s->h[1] == 0 && s->c[0] == 'q' && s->c[1] == 0;
}

int main(void) {
    struct P lp = { "d", "ef", 8 };
    struct W lw = { L"xy", u"z", "q" };
    wchar_t l1[] = L"ab";
    char16_t l2[4] = u"ab";
    char32_t l3[] = { U"\U0001F600" };
    static wchar_t s1[] = L"st";
    static char16_t s2[4] = u"st";
    char16_t lm[2][3] = { u"ab", u"c" };
    char cm[][4] = { "ab", "c" };
    const wchar_t *cl = (wchar_t[]){ L"cl" };
    static const char16_t want_g4[] = { 0xd83d, 0xde00, 0 };

    if (gp.p[0][0] != 'a' || gp.p[1][1] != 'c' || gp.n != 7) return 1;
    if (lp.p[0][0] != 'd' || lp.p[1][1] != 'f' || lp.n != 8) return 2;
    if (!check_w(&gw) || !check_w(&gwb) || !check_w(&lw)) return 3;
    if (sizeof g1 != 3 * sizeof(wchar_t) || g1[0] != 'a' || g1[1] != 'b' || g1[2] != 0) return 4;
    if (sizeof g2 != 8 || g2[1] != 'b' || g2[2] != 0 || g2[3] != 0) return 5;
    if (sizeof g3 != 8 || g3[0] != 0x1F600 || g3[1] != 0) return 6;
    if (sizeof g4 != 6 || !same(g4, want_g4, 6)) return 7;
    if (sizeof l1 != 12 || l1[0] != 'a' || l1[1] != 'b' || l1[2] != 0) return 8;
    if (sizeof l2 != 8 || l2[1] != 'b' || l2[2] != 0 || l2[3] != 0) return 9;
    if (sizeof l3 != 8 || l3[0] != 0x1F600 || l3[1] != 0) return 10;
    if (sizeof s1 != 12 || s1[1] != 't' || s1[2] != 0) return 11;
    if (sizeof s2 != 8 || s2[1] != 't' || s2[3] != 0) return 12;
    if (gm[0][1] != 'b' || gm[0][2] != 0 || gm[1][0] != 'c' || gm[1][1] != 0) return 13;
    if (lm[0][1] != 'b' || lm[0][2] != 0 || lm[1][0] != 'c' || lm[1][1] != 0) return 14;
    if (sizeof cm != 8 || cm[0][1] != 'b' || cm[1][0] != 'c' || cm[1][1] != 0) return 15;
    if (cl[0] != 'c' || cl[1] != 'l' || cl[2] != 0) return 16;
    if (sizeof u"ab" != 6 || sizeof U"ab" != 12 || sizeof L"ab" != 12) return 17;
#if !(__STDC_UTF_16__ && __STDC_UTF_32__)
    return 18;
#endif
    return 0;
}
