/* libcfuzz.c -- random calls on the C library, from a seed: printf, the
 * strto* family, scanf, the string functions, streams, time, malloc and
 * qsort, the wide strings.  Built with the host's compiler and library, with
 * clang and runtime/, and with stage08 cc and its libc; the three must print
 * the same (../run-libc-fuzz.sh).  A call whose answer C leaves open, or that
 * macOS and glibc answer differently, is not made: integers that do not
 * fit, an item that only begins a number ("0x", "1e+"; both of theirs
 * differ from the text of C11, regression/libc-conformance/c11-7.21.md),
 * %a of a subnormal (and macOS now and then leaves a zero on the end of
 * %g, 6.54880e+06: once in a million lines), a stream turned from reading to writing with no seek.
 *
 *     libcfuzz FIRST LAST [KINDS]     KINDS: digits, 0 printf .. 7 wide */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <time.h>
#include <wchar.h>
static unsigned st;
static unsigned rnd(void) { st ^= st << 13; st ^= st >> 17; st ^= st << 5; return st * 2654435761u >> 7; }
static unsigned R(unsigned n) { return rnd() % n; }
static unsigned word(void) { unsigned a = rnd(), b = rnd(); a = a << 16 ^ b; switch (R(6)) { case 0: return R(20); case 1: return 0u - R(20); case 2: return 1u << R(32); case 3: return (1u << R(32)) - 1; default: return a >> R(32); } }
static unsigned long long dword(void) { unsigned long long h = word(); return R(3) ? h << 32 | word() : R(2) ? h : 1ull << R(64); }
static double dbl(void) {
    double d; unsigned long long u; int k = R(9);
    if (k == 0) return (int)word();
    if (k == 1) return (int)R(2000) / 8.0;
    if (k == 2) return (int)R(100000) / 1000.0;
    if (k == 3) return R(2) ? 0.0 : -0.0;
    if (k == 4) return R(2) ? 9.5 + R(3) : 0.5 + R(5);
    if (k == 5) { d = 1; for (u = R(40); u; u--) d *= 10; return R(2) ? d : 1 / d; }
    if (k == 6) { d = 1e300; return R(2) ? d * 1e10 : -d * d; }
    u = dword(); if (k == 7) u = (u & 0x800FFFFFFFFFFFFFull) | (unsigned long long)(1023 - 40 + R(80)) << 52;
    memcpy(&d, &u, 8); return d == d ? d : 1.5;
}
static void f_printf(void) {
    char f[80], out[3000]; int n = 0, r, w = 0, p = 0, stw = 0, stp = 0; char c;
    const char *convs = "diuxXodiuxXofFeEgGaAsc"; const char *len = ""; const char *all = "-+ #0"; int k;
    c = convs[R(22)];
    f[n++] = '<'; f[n++] = '%';
    for (k = 0; k < 5; k++) if (R(4) == 0) {
        if (all[k] == '#' && strchr("diusc", c)) continue;
        if (all[k] == '0' && strchr("sc", c)) continue;
        if ((all[k] == '+' || all[k] == ' ') && strchr("uxXosc", c)) continue;
        f[n++] = all[k];
    }
    if (R(2)) { if (R(4) == 0) { stw = 1; w = (int)R(60) - 20; f[n++] = '*'; } else n += sprintf(f + n, "%u", 1 + R(R(8) ? 30 : 300)); }
    if (R(2) && c != 'c' && c != 'a' && c != 'A') { f[n++] = '.'; if (R(4) == 0) { stp = 1; p = (int)R(40) - 5; f[n++] = '*'; } else if (R(5)) n += sprintf(f + n, "%u", R(R(6) ? 22 : 120)); }
    if (strchr("diuxXo", c)) { const char *ls[] = {"", "hh", "h", "l", "ll", "j", "z", "t"}; len = ls[R(6)]; }
    strcpy(f + n, len); n += strlen(len); f[n++] = c; f[n++] = '>'; f[n] = 0;
    memset(out, '~', 40);
    { size_t cap = R(3) ? sizeof out : R(40);
#define GO(v) (stw ? stp ? snprintf(out, cap, f, w, p, v) : snprintf(out, cap, f, w, v) : stp ? snprintf(out, cap, f, p, v) : snprintf(out, cap, f, v))
    if (strchr("fFeEgGaA", c)) { double d = dbl(); if (strchr("aA", c) && d < 3e-308 && d > -3e-308 && d != 0) d = 0.1; r = GO(d); }
    else if (c == 's') { static const char *s[] = {"", "a", "hello", "a longer string than that", "tab\there"}; r = GO(s[R(5)]); }
    else if (c == 'c') r = GO((int)(32 + R(90)));
    else if (!strcmp(len, "ll") || !strcmp(len, "j")) r = GO(dword());
    else if (!strcmp(len, "l")) r = GO(c == 'd' || c == 'i' ? (long)(int)word() : (long)(unsigned)word());
    else r = GO(word());
    if (cap) out[cap - 1 < sizeof out - 1 ? cap - 1 : sizeof out - 1] = 0, printf("P %s cap %u r %d [%s]\n", f, (unsigned)cap, r, out);
    else printf("P %s cap 0 r %d\n", f, r); }
}
static void pd(double d) { unsigned long long u; memcpy(&u, &d, 8); printf(" %llx", u); }
static int num(char *b) {   /* text that is, or nearly is, a number */
    int n = 0, k, i;
    static const char *odd[] = {"0x", "0X1", "inf", "nan", "infinity", "INFINIT", "0x.p1", "+", "-", "1e", "1e+", ".", "-.5", "0x1p", "0x1.8p3", "08", "1.5.5", "infx", "nan(", "nan(12)", "1e5000", "1e-5000", "0x1p-1080", "0e999999999999", "+-3"};
    if (R(3) == 0) b[n++] = " \t\n\v"[R(4)];
    if (R(6) == 0) { strcpy(b + n, odd[R(sizeof odd / sizeof odd[0])]); return n + strlen(b + n); }
    if (R(3) == 0) b[n++] = "+-"[R(2)];
    if (R(5) == 0) { b[n++] = '0'; b[n++] = "xX"[R(2)]; k = R(20); for (i = 0; i < k; i++) b[n++] = "0123456789abcdefABCDEFg"[R(23)]; if (R(3) == 0) b[n++] = 'p', b[n++] = '1' + R(9); }
    else { k = R(R(4) ? 12 : 45); for (i = 0; i < k; i++) b[n++] = '0' + R(10); if (R(3) == 0) { b[n++] = '.'; k = R(25); for (i = 0; i < k; i++) b[n++] = '0' + R(10); } if (R(4) == 0) n += sprintf(b + n, "%c%s%u", "eE"[R(2)], R(3) ? R(2) ? "+" : "-" : "", R(R(3) ? 40 : 400)); }
    if (R(4) == 0) b[n++] = " z,%x"[R(5)];
    b[n] = 0; return n;
}
static void f_strto(void) {
    char b[200], *e; int base = R(3) ? (R(2) ? 10 : R(2) ? 0 : 16) : 2 + R(35); num(b); errno = 0;
    switch (R(5)) {
    case 0: { long long v = strtoll(b, &e, base); printf("L [%s] %d %lld %d %d\n", b, base, v, (int)(e - b), errno == ERANGE); break; }
    case 1: { unsigned long long v = strtoull(b, &e, base); printf("U [%s] %d %llu %d\n", b, base, v, (int)(e - b)); break; }
    case 2: { double v = strtod(b, &e); if (v != v) printf("D nan %d\n", (int)(e - b)); else pd(v), printf("D [%s] %d\n", b, (int)(e - b)); break; }
    case 3: { float v = strtof(b, &e); if (v != v) printf("F nan %d\n", (int)(e - b)); else pd(v), printf("F [%s] %d\n", b, (int)(e - b)); break; }
    default: { long long v; e = b; v = strtoll(b, 0, 10); if (v > -2147483648LL && v < 2147483647LL) printf("I [%s] %d %ld %ld\n", b, atoi(b), atol(b), strtol(b, &e, 10)); }
    }
}
static void f_scan(void) {
    char b[600], f[80]; int n = 0, k, m = 1 + R(3), r, fn = 0, pos = -1; int kinds[3], part = 0; int i; union { int i; short h; signed char c; long long l; double d; float f; char s[256]; } v[3];
    memset(v, 0, sizeof v);
    for (k = 0; k < m; k++) {
        do kinds[k] = R(10); while (part && kinds[k] < 5);     /* no integer from the rest of an item: it may be out of range */
        if (kinds[k] >= 7) part = 1;
        if (kinds[k] == 7) n += sprintf(b + n, "%s ", R(2) ? "word" : "w,y-z");
        else if (kinds[k] < 5 && R(8)) { n += sprintf(b + n, R(3) ? "%s%d%s" : kinds[k] == 1 || kinds[k] == 2 ? "%s%#x%s" : "%s%#o%s", R(4) ? "" : R(2) ? "+" : " ", kinds[k] == 4 ? (int)R(30000) : (int)(word() >> 2), " "); }
        else { char t[200]; num(t); if (kinds[k] < 5) strcpy(t, "zz"); if (strpbrk(t, "xXiInN") || !t[0] || strchr("e+-", t[strlen(t) - 1])) strcpy(t, "2.5e3"); if (strlen(t) > 8) strcpy(t, "1.25"); if (strstr(t, "nan(") || strlen(t) > 60) strcpy(t, "17"); n += sprintf(b + n, "%s%s", t, R(4) ? " " : ""); }
        if (k && R(4) == 0) fn += sprintf(f + fn, R(2) ? " " : ",");
        f[fn++] = '%';
        { int wd = R(4) == 0 && (kinds[k] == 0 || kinds[k] == 3 || (kinds[k] == 4 && k == m - 1)) ? 1 + R(6) : 0; if (wd) fn += sprintf(f + fn, "%d", wd); }
        fn += sprintf(f + fn, "%s", ((const char *[]){"d", "i", "x", "lld", "hd", "lf", "f", "200s", "200[0-9a-f.+-]", "c"})[kinds[k]] + (kinds[k] == 7 || kinds[k] == 8 ? (f[fn - 1] != '%' ? 3 : 0) : 0));
    }
    strcpy(f + fn, "%n");
    r = sscanf(b, f, &v[0], m > 1 ? (void *)&v[1] : (void *)&pos, m > 2 ? (void *)&v[2] : (void *)&pos, &pos);
    printf("S [%s] [%s] %d %d", b, f, r, pos);
    for (i = 0; i < r && i < m; i++) switch (kinds[i]) {
        case 0: case 1: case 2: { printf(" %d", v[i].i); break; }
        case 3: printf(" %lld", v[i].l); break; case 4: printf(" %d", v[i].h); break;
        case 5: if (v[i].d == v[i].d) pd(v[i].d); break; case 6: if (v[i].f == v[i].f) pd(v[i].f); break; default: printf(" %.8s", v[i].s); }
    printf("\n");
}
static int off(const void *q, const void *s) { return q ? (int)((const char *)q - (const char *)s) : -1; }
#define OFF(q, s) off(q, s)
static int sg(int x) { return (x > 0) - (x < 0); }
static void f_str(void) {
    static const char *al = "abA.\x80\xffz"; char a[64], b[64], c[160]; int n = R(24), m = R(R(2) ? 4 : 24), i, k = R(30), o = R(4); char *p; size_t z;
    for (i = 0; i < n; i++) a[i] = al[R(7)]; a[n] = 0; for (i = 0; i < m; i++) b[i] = al[R(7)]; b[m] = 0;
    if (R(3) == 0) { strcpy(b, a); if (n) b[R(n)] = al[R(7)]; }
    i = R(7); printf("T %d %d %d %d", sg(strcmp(a, b)), sg(strncmp(a, b, k)), sg(memcmp(a, b, n < (int)strlen(b) ? n : strlen(b))), OFF(strstr(a, b), a));
    printf(" %d %d %d %d", OFF(strchr(a, al[i]), a), OFF(strrchr(a, al[i]), a), OFF(memchr(a, al[i], n), a), OFF(strpbrk(a, b), a));
    printf(" %d %d %d %d %d", (int)strspn(a, b), (int)strcspn(a, b), (int)strnlen(a, k), sg(strcasecmp(a, b)), sg(strncasecmp(a, b, k)));
    memset(c, '~', 160); c[159] = 0; strncpy(c + o, a, k); for (z = 0, i = 0; i < 60; i++) z = z * 31 + (unsigned char)c[i]; printf(" %u", (unsigned)z);
    memset(c, '~', 160); strcpy(c + o, a); strncat(c + o, b, k); strcat(c + o, a); for (z = 0, i = 0; i < 150; i++) z = z * 31 + (unsigned char)c[i]; printf(" %u", (unsigned)z);
    memmove(c + R(20), c + R(20), R(60)); memset(c + R(30), R(256), R(40)); memcpy(c + 100 + R(8), c + R(8), R(40)); for (z = 0, i = 0; i < 160; i++) z = z * 31 + (unsigned char)c[i]; printf(" %u", (unsigned)z);
    strcpy(c, a); for (p = strtok(c, b); p; p = strtok(NULL, b)) printf(" %d:%d", (int)(p - c), (int)strlen(p));
    printf("\n");
}
static void show(const char *n, int r, FILE *f) { printf(" %s=%d", n, r); if (f) printf("(%ld,%d,%d)", ftell(f), feof(f) != 0, ferror(f) != 0); }
static void f_stdio(void) {     /* a stream, its uses in the orders C defines */
    static const char *modes[] = {"r", "w", "a", "r+", "w+", "rb", "rb+"}; static char buf[9100]; int i, m = R(7), last = 0, r, un = 0, big = R(4) == 0; FILE *f;
    int rd = m != 1 && m != 2, wr = m != 0 && m != 5; char ub[300];
    f = fopen("libcfuzz.tmp", "wb"); r = R(3) ? R(200) : R(9000); for (i = 0; i < r; i++) fputc(R(12) ? 'a' + R(26) : '\n', f); fclose(f);
    f = fopen("libcfuzz.tmp", modes[m]); printf("F %s len %d", modes[m], r); if (!f) { printf(" none\n"); return; }
    if (R(3) == 0) { int s = 1 + R(299); setvbuf(f, R(2) ? ub : NULL, R(2) ? _IOFBF : R(2) ? _IOLBF : _IONBF, s); }
    for (i = 0; i < 14; i++) {
        int op = R(16); if (op == 11 && un) op = 13;     /* a seek that fails with a character put back: macOS loses its place */
        if (m == 2 && op > 10 && op != 14) op = 8; int n = R(big ? 9000 : 60);
        if (op < 6 && rd) {
            if (last == 2) fseek(f, 0, SEEK_CUR); last = 1;
            if (op == 0) { r = fgetc(f); show("gc", r, f); if (r != EOF && !un && R(2)) { r = ungetc(R(3) ? r : 'U', f); un = 1; show("ug", r, f); } else un = 0; }
            else if (op == 1) { int k; unsigned h = 0; r = fread(buf, 1, n, f); if (n) un = 0; for (k = 0; k < r; k++) h = h * 31 + (unsigned char)buf[k]; show("rd", r, f); printf("%u", h); }
            else if (op == 2) { char *p = fgets(buf, n + 2, f); un = 0; show("gs", p ? (int)strlen(p) : -1, f); if (p) printf("%.6s", buf[0] == '\n' ? "nl" : buf); }
            else if (op == 3) { int sz = 1 + R(9), q = R(20); r = fread(buf, sz, q, f); if (q) un = 0; show("rn", r, f); }
            else if (op == 4) { int a = -7; r = fscanf(f, " %3d", &a); un = 0; show("sc", r, f); printf("%d", a); un = 2; if (feof(f)) un = 0; if (un) { fseek(f, 0, SEEK_CUR); un = 0; } }
            else { char *l = NULL; size_t c = 0; r = getline(&l, &c, f); un = 0; show("gl", r, f); free(l); }
        } else if (op < 11 && wr) {
            if (last == 1) { fseek(f, 0, SEEK_CUR); un = 0; } last = 2;
            memset(buf, 'A' + R(26), n + 8); if (n && R(2)) buf[R(n)] = '\n'; buf[n] = 0;
            if (op == 6) { int c = R(300); show("pc", fputc(c == '+' || c == '-' ? 'p' : c, f), f); } else if (op == 7) show("wr", fwrite(buf, 1, n, f), f);
            else if (op == 8) show("ps", fputs(buf, f) >= 0, f); else if (op == 9) show("pf", fprintf(f, "%d:%s", n, buf), f); else show("wn", fwrite(buf, 1 + n / 3, 3, f), f);
        } else if (op == 11) { long o = R(3) ? (long)R(big ? 9000 : 250) : -(long)R(300); int w = R(3); if (w == 2) o = -o; show("sk", fseek(f, o, w == 0 ? SEEK_SET : w == 1 ? SEEK_CUR : SEEK_END) != 0, f); last = 0; un = 0; r = fseek(f, 0, SEEK_CUR); }
        else if (op == 12) { rewind(f); show("rw", 0, f); last = un = 0; }
        else if (op == 13) { clearerr(f); show("ce", 0, f); }
        else if (op == 14 && last != 1) { show("fl", fflush(f), f); }
        else if (op == 15) { fpos_t p; fgetpos(f, &p); if (R(2)) { fseek(f, 0, SEEK_END); fsetpos(f, &p); last = un = 0; } show("po", 0, f); }
    }
    show("cl", fclose(f), NULL);
    f = fopen("libcfuzz.tmp", "rb"); { unsigned h = 0; int c, n = 0; while ((c = getc(f)) != EOF) h = h * 31 + c, n++; printf(" => %d %u\n", n, h); } fclose(f);
}
static void f_time(void) {
    struct tm t, *g; time_t x = R(2) ? (long long)(int)word() : (long long)(dword() >> (24 + R(38))); char b[300]; static const char *fm = "%a|%A|%b|%B|%c|%C|%d|%D|%e|%F|%g|%G|%H|%I|%j|%m|%M|%p|%r|%R|%S|%T|%u|%U|%V|%w|%W|%x|%X|%y|%Y";
    if (R(2)) x = -x; if (x < -30000000000LL) x = -x;     /* the year in four digits: libraries differ on padding it */ if (x > 250000000000LL) x %= 250000000000LL; g = gmtime(&x); t = *g; strftime(b, sizeof b, fm, g); printf("M %lld %s", (long long)x, b); printf(" %s", asctime(g));
    x = (int)word(); if (x < 0) x = -x; t = *localtime(&x); printf("M %lld %d %d %d %d %d %d", (long long)x, t.tm_mon, t.tm_mday, t.tm_hour, t.tm_wday, t.tm_yday, t.tm_isdst);
    t.tm_mon += (int)R(40) - 20; t.tm_mday += (int)R(100) - 50; t.tm_hour += (int)R(100) - 50; t.tm_min += (int)R(300) - 150; t.tm_sec += (int)R(9999) - 5000; t.tm_isdst = -1; x = mktime(&t);
    printf(" -> %d-%d-%d %d %d\n", t.tm_year, t.tm_mon, t.tm_mday, t.tm_wday, t.tm_yday);
}
static int cmpi(const void *a, const void *b) { int x = *(const int *)a, y = *(const int *)b; return (x > y) - (x < y); }
static void f_alloc(void) {    /* blocks keep what was put in them and do not overlap */
    static unsigned char *p[24]; static unsigned n[24]; static unsigned char tag[24]; int k, i; unsigned j; int a[300], m = R(300), s = 1 + R(200), key, *q;
    for (i = 0; i < 60; i++) { k = R(24);
        for (j = 0; j < n[k]; j++) if (p[k][j] != (unsigned char)(tag[k] + j)) { printf("A corrupt\n"); return; }
        if (R(3) == 0) { free(p[k]); p[k] = NULL; n[k] = 0; continue; }
        j = 1 + R(R(5) ? 100 : 3000);
        if (p[k] && R(2)) { unsigned o = n[k] < j ? n[k] : j, z; p[k] = realloc(p[k], j); for (z = 0; z < o; z++) if (p[k][z] != (unsigned char)(tag[k] + z)) { printf("A realloc\n"); return; } }
        else { free(p[k]); if (R(3) == 0) { unsigned z; p[k] = calloc(j, 1); for (z = 0; z < j; z++) if (p[k][z]) { printf("A calloc\n"); return; } } else if (R(4) == 0) { unsigned al = 8u << R(7); j = (j + al - 1) / al * al; p[k] = aligned_alloc(al, j); if ((unsigned long)p[k] % al) { printf("A align\n"); return; } } else p[k] = malloc(j); }
        n[k] = j; tag[k] = R(256); for (j = 0; j < n[k]; j++) p[k][j] = tag[k] + j; }
    for (i = 0; i < m; i++) a[i] = R(s); qsort(a, m, sizeof a[0], cmpi); for (i = 1; i < m; i++) if (a[i - 1] > a[i]) { printf("A qsort\n"); return; }
    key = R(s); q = bsearch(&key, a, m, sizeof a[0], cmpi); printf("A ok %d\n", q ? *q : -1);
}
static void f_wide(void) {
    wchar_t a[40], b[40], o[80], *e; int n = R(20), m = R(4), i; char t[200]; for (i = 0; i < n; i++) a[i] = L"abAz."[R(5)]; a[n] = 0; for (i = 0; i < m; i++) b[i] = L"abAz."[R(5)]; b[m] = 0;
    printf("W %d %d %d %d %d", sg(wcscmp(a, b)), sg(wcsncmp(a, b, R(9))), (int)wcsspn(a, b), (int)wcscspn(a, b), (e = wcsstr(a, b)) ? (int)(e - a) : -1);
    i = swprintf(o, R(2) ? 80 : 12, L"%5d|%-8ls|%.3s|%x|%g", (int)word(), b, "narrow", word(), (double)R(1000) / 8); printf(" %d", i < 0 ? -1 : i); if (i >= 0) printf(" [%ls]", o);
    num(t); for (i = 0; t[i]; i++) o[i] = t[i]; o[i] = 0; { double d = wcstod(o, &e); if (d == d) pd(d); printf(" %d", (int)(e - o)); } { long long v = wcstoll(o, &e, 10); printf(" %lld %d\n", v, (int)(e - o)); }
}
int main(int argc, char **argv) {
    unsigned s, a = argc > 1 ? atoi(argv[1]) : 1, b = argc > 2 ? atoi(argv[2]) : a + 100; const char *only = argc > 3 ? argv[3] : 0;
    void (*fn[])(void) = {f_printf, f_strto, f_scan, f_str, f_stdio, f_time, f_alloc, f_wide}; int i;
    for (s = a; s < b; s++) for (i = 0; i < 8; i++) { int k, times = i < 4 ? 8 : 1; if (only && !strchr(only, '0' + i)) continue; st = s * 40503u + i * 77 + 1; for (k = 0; k < 4; k++) rnd(); printf("#%u.%d\n", s, i); for (k = 0; k < times; k++) fn[i](); }
    remove("libcfuzz.tmp"); return 0;
}
