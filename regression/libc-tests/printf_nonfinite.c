/* printf where the host's library cannot be asked (macOS prints a NaN
 * without its sign and rounds %.0a's ties down), and where one source,
 * runtime/printf_enhanced.c, is both libraries' printf:
 *   - no zeros pad an infinity or a NaN (7.21.6.1p6), though spaces do;
 *   - a NaN shows its sign bit, [-]nan, in every conversion (%a did and
 *     %f, %e, %g did not);
 *   - %a rounds to nearest, ties to even, and with precision 0 the digit
 *     kept is the leading one: 1.5 is 0x2p+0, as glibc has it. */
#include <stdio.h>
#include <math.h>

int main(void)
{
    double nn = -NAN;
    printf("[%010f|%10f|%+010e|%010g|%010a|%08F]\n",
           INFINITY, -INFINITY, NAN, nn, INFINITY, NAN);
    printf("[%f|%e|%g|%a|%E|%+f]\n", nn, nn, nn, nn, nn, NAN);
    printf("[%010.2f|%+08.1e|%010a]\n", -1.5, 2.0, 1.0);
    printf("[%.0a|%.0a|%.0a|%.0a|%.1a|%.1a|%.0A]\n",
           1.5, 2.5, 0.75, 3.5, 1.03125, 1.09375, 1.5);
    return 0;
}
