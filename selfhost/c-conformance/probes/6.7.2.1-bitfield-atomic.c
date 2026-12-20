// 6.7.2.1p5  whether a bit-field may have an atomic type is
// implementation-defined; not here, as not under clang
// expect: reject
struct S { _Atomic int a : 3; };
int main(void) { return 0; }
