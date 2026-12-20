/* Translation phases 1 and 2, and the lexical elements (C11 5.1.1.2,
 * 5.2.1.1, 6.4), as the C manual's chapter 3 found them: trigraphs were
 * not replaced, a backslash-newline joined lines only in directives and
 * literals, \u names were another name's spelling (caf_u00e9) and
 * \U000000e9 not \u00e9's, '\u0040' was the characters 0040, and
 * double long and long const int were refused.  Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

??=define TRI(a) a??(1??)
int caf_u00e9 = 1;
int caf\u00e9 = 2;
static int r??/
esult = 3;
#define S(x) #x
#define TWICE(n\u00e9) (2 * n\u00e9)
double long dl = 1.5;
long const int lci = 7;
unsigned volatile int uvi = 8;
static unsigned const long ucl = 9;

int main(void)
{
    int arr[3] = ??< 10, 20, 30 ??>;
    int \U000000e9t\u00e9 = 5;
    const char *t = "a??!b";
    const char *s = "ab\
cd";
    // a comment that goes on \
    fails = 99;
    check(TRI(arr) == 20, 1);
    check((6 ??' 3) == 5 && (??-0) == -1 && (1 ??! 2) == 3, 2);
    check(t[1] == '|' && t[2] == 'b' && t[3] == 0, 3);
    check(s[2] == 'c' && s[4] == 0, 4);
    check(result == 3, 5);
    check(caf_u00e9 == 1 && caf\u00e9 == 2, 6);
    check(\u00e9t\u00e9 == 5 && \U000000E9t\u00E9 == 5, 7);
    check(TWICE(4) == 8, 8);
    check('\u0040' == 64 && '\u0060' == 96 && L'\u00e9' == 233, 9);
    check(S(caf\u00e9)[3] == (char)0xc3 && sizeof S(caf\u00e9) == 6, 10);
    check(sizeof dl == 8 && lci == 7 && uvi == 8 && ucl == 9, 11);
    check(dl == 1.5, 12);
    return fails;
}
