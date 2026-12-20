// 6.10.6p2  #pragma STDC CX_LIMITED_RANGE in a structure's definition:
// clang refuses it, and stage08 took it
// expect: reject
struct s {
    int a;
#pragma STDC CX_LIMITED_RANGE ON
    int b;
};
int main(void) { struct s v = { 0, 0 }; return v.a + v.b; }
