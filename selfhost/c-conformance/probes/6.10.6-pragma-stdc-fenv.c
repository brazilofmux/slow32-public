// 6.10.6p2, 7.6.1  #pragma STDC FENV_ACCESS and FENV_ROUND are passed
// over with a warning, as clang does on SLOW-32; in silence before
// expect: warnings
#include <stdio.h>
#pragma STDC FENV_ACCESS ON
#pragma STDC FENV_ROUND FE_UPWARD
int main(void) {
    {
#pragma STDC FP_CONTRACT OFF
#pragma STDC CX_LIMITED_RANGE DEFAULT
        printf("%d\n", 1);
    }
    return 0;
}
