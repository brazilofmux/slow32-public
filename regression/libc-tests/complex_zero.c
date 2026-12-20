/* HOSTLEG -- the signs of zeros in complex division.  The division
 * routines (runtime/complex_rt.c, __divdc3 and __divsc3, which both
 * compilers call) form each numerator with one rounding, adding back the
 * product's rounding error; an error of +0 added to a numerator of -0
 * made it +0, so (-0 + 0i) / (0 - 2i) had a real part of +0 where the
 * arithmetic, -0 + -0 over 4, gives -0 (the C manual's chapter 14).
 * Every combination of signed zeros and small integers, in both types;
 * the quotients are exact, and the host's library prints the same. */
#include <complex.h>
#include <math.h>
#include <stdio.h>

static void show(double re, double im)
{
    printf(" %s%g%s%gi", signbit(re) ? "-" : "+", fabs(re), signbit(im) ? "-" : "+", fabs(im));
}

int main(void)
{
    static const double v[] = { 0.0, -0.0, 1.0, -2.0 };
    volatile double a, b, c, d;
    int i, j, k, l;

    for (i = 0; i < 4; i++)
        for (j = 0; j < 4; j++) {
            a = v[i];
            b = v[j];
            printf("%c%g%c%gi:", signbit(a) ? '-' : '+', fabs(a), signbit(b) ? '-' : '+', fabs(b));
            for (k = 0; k < 4; k++)
                for (l = 0; l < 4; l++) {
                    double complex q;
                    float complex qf;
                    c = v[k];
                    d = v[l];
                    if (c == 0 && d == 0)
                        continue;
                    q = CMPLX(a, b) / CMPLX(c, d);
                    qf = CMPLXF((float)a, (float)b) / CMPLXF((float)c, (float)d);
                    show(creal(q), cimag(q));
                    if (signbit(crealf(qf)) != signbit(creal(q)) || signbit(cimagf(qf)) != signbit(cimag(q)))
                        printf("(float differs)");
                }
            printf("\n");
        }
    return 0;
}
