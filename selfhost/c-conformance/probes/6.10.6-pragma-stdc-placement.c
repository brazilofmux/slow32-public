// 6.10.6p2, 7.12.2p2  #pragma STDC FP_CONTRACT goes at file scope or
// at the start of a compound statement; clang refuses it after a
// declaration in a block, and stage08 took it there
// expect: reject
int main(void) {
    int a = 1;
#pragma STDC FP_CONTRACT OFF
    return a - 1;
}
