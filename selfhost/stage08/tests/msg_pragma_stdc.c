/* #pragma STDC's warnings, clang's (selfhost ISSUES-148) */
#pragma STDC FOO
#pragma STDC FP_CONTRACT MAYBE
#pragma STDC CX_LIMITED_RANGE
#pragma STDC FENV_ACCESS ON
_Pragma("STDC FENV_ROUND FE_UPWARD")
#define ON OFF
#pragma STDC FP_CONTRACT ON
int main(void) { return 0; }
