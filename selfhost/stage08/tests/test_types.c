/* Types and conversions (C11 6.2, 6.3), as the C manual's chapter 5
 * found them: a call through a function-pointer parameter that came
 * first did not convert its arguments (f(5) for double (*f)(double)
 * passed the int), an enumeration with no negative constant was int
 * where clang has unsigned int, and a function declared to return a
 * structure not yet complete was refused, as was a global of a
 * function-pointer typedef initialized with a function.  Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

static double half(double x) { return x / 2; }
static long long triple(long long x) { return x * 3; }
static float plus(float x) { return x + 0.5f; }
static double apply(double (*f)(double), int v) { return f(v); }
static long long apply2(long long (*g)(long long), int v) { return g(v); }
static float apply3(float (*h)(float), int v) { return h(v); }
static double later(int n, double (*f)(double)) { return f(n); }

enum color { RED, GREEN };
enum sign { MINUS = -1, PLUS = 1 };
#define IS_UNSIGNED(x) _Generic((x), unsigned: 1, default: 0)

typedef double (*unary_t)(double);
unary_t halver = half;
static unary_t also = &half;

struct pair;
struct pair make(int a, int b);
struct pair { int a, b; };

int main(void)
{
    enum color c = RED;
    enum sign s = PLUS;
    struct pair p;
    check(apply(half, 5) == 2.5, 1);
    check(apply2(triple, -4) == -12, 2);
    check(apply3(plus, 2) == 2.5f, 3);
    check(later(3, half) == 1.5, 4);
    check(!(c > -1) && s > -1, 5);
    check(IS_UNSIGNED(c) && !IS_UNSIGNED(s) && !IS_UNSIGNED(RED), 6);
    check((c - 1) / 2 == 2147483647u, 7);
    p = make(3, 4);
    check(p.a == 3 && p.b == 4, 8);
    check(sizeof c == 4 && sizeof(enum sign) == 4, 9);
    check(halver(3) == 1.5 && also(1) == 0.5, 10);
    return fails;
}

struct pair make(int a, int b)
{
    struct pair r;
    r.a = a;
    r.b = b;
    return r;
}
