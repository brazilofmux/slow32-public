/* Expressions (C11 6.5, 6.6), as the C manual's chapter 6 found them:
 * a compound assignment to a bit-field had the uncut value ((s.x += 1)
 * for a 3-bit x holding 7 was 8), took a floating rhs for an integer
 * (s.x += 1.75 left x alone) and divided a narrow unsigned field
 * unsigned; ++ and += on a _Bool bit-field stored the low bit (2 was
 * 0); b += 0.5 on a _Bool was 0; a static initializer of floating
 * operands read each as an integer (!0.5 was 1) and refused _Alignof
 * beside them; ?: of void * and const char * dropped the const; and a
 * call through double (*hp)() was "too many arguments".  Returns 0. */
static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

struct bf { unsigned x : 3; int y : 4; unsigned z : 5; _Bool d : 1; };

static int not_half = !0.5;
static int either = 0.5 || 0;
static int truth = (_Bool)0.5 + !!3.0 + (3.0 && 0.0);
static int less = 1.5 < 2;
static int mixed = (int)(3.9 * 2) + _Alignof(int);

static double half(double x) { return x / 2; }

#define TY(x) _Generic((x), void *: 1, const void *: 2, default: 0)

int main(void)
{
    struct bf s = { 7, 7, 1, 1 };
    _Bool b = 0;
    void *vp = &s;
    const char *ccp = "s";
    double (*hp)() = half;
    int a;
    a = (s.x += 1);
    check(a == 0 && s.x == 0, 1);
    a = (s.y += 1);
    check(a == -8, 2);
    a = (s.z *= 40);
    check(a == 8, 3);
    s.x = 1; s.x += 1.75;
    s.y = 2; s.y *= 2.5;
    s.z = 3; s.z /= 0.5;
    check(s.x == 2 && s.y == 5 && s.z == 6, 4);
    s.x = 6; s.x /= -2;
    check(s.x == 5, 5);
    s.d++;
    check(s.d == 1, 6);
    s.d = 0; s.d += 2;
    check(s.d == 1, 7);
    s.d = 0; s.d -= 1;
    check(s.d == 1, 8);
    b += 0.5;
    check(b == 1, 9);
    s.d = 0; s.d += 0.25;
    check(s.d == 1, 10);
    check(not_half == 0 && either == 1 && truth == 2 && less == 1, 11);
    check(mixed == 11, 12);
    check(TY(1 ? vp : ccp) == 2, 13);
    check(hp(9.0) == 4.5, 14);
    return fails;
}
