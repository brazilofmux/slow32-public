/* A STDC pragma's extra tokens: clang's warning, then the error its
 * stray pragma makes in a block (selfhost ISSUES-148) */
int main(void) {
#pragma STDC FP_CONTRACT OFF extra
    return 0;
}
