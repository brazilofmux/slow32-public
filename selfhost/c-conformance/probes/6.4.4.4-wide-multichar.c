// 6.4.4.4p11  a wide constant of two characters: implementation-defined,
// and refused, as clang refuses it
// expect: reject
int c = L'ab';
int main(void) { return 0; }
