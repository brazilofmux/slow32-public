/* A string literal that begins an expression in an initializer is not
 * the string that initializes a whole array (6.7.9p14): in
 *     char c[2] = { "xyz"[i], 0 };
 * the braces hold a list whose first element is a character.  It was
 * "expected '}' before '['": after { the literal was taken for { "str" }.
 * The test after the literal -- an operator follows it, after any
 * literals it concatenates with and any comment -- was + and - alone,
 * and for file-scope pointers only.  Found by the C manual's chapter 13.
 * Returns 0. */
char gd[3] = { "ab" /* a comment */ };
char *gp = "hello" + 1;
const char *gq = ("world") + 2;
struct gs { char s[4]; char *p; char c; } gt = { "ab", "cd" + 1, 'f' };
char gm[2][3] = { "ab", { "cd" } };

static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

int main(void)
{
    int i = 2;
    char c[2] = { "xyz"[i], 0 };
    char d[3] = { "ab"[0] + 1, "q"[0] };
    char e[4] = { "abc" };
    char f[4] = { "ab" // a comment
    };
    char *p = "hello" + 2, *q = { "abc" + 1 };
    char m[2][3] = { { "ab" }, { "cd"[0], "ef"[1] } };
    struct gs t = { "xy", "pq" + 1, "uv"[i - 1] };
    int n[2] = { "abc"[0] > 'a', sizeof "abc" };

    check(c[0] == 'z' && c[1] == 0 && d[0] == 'b' && d[1] == 'q', 1);
    check(e[2] == 'c' && e[3] == 0 && f[1] == 'b' && f[2] == 0, 2);
    check(p[0] == 'l' && q[0] == 'b', 3);
    check(m[0][1] == 'b' && m[1][0] == 'c' && m[1][1] == 'f', 4);
    check(t.s[1] == 'y' && t.p[0] == 'q' && t.c == 'v', 5);
    check(n[0] == 0 && n[1] == 4, 6);
    check(gd[1] == 'b' && gp[0] == 'e' && gq[0] == 'r', 7);
    check(gt.p[0] == 'd' && gt.c == 'f' && gm[1][1] == 'd', 8);
    return fails;
}
