// 6.5.16p2  a member of a member that is const, at any depth, makes a
// struct not a modifiable lvalue; asked of the inner structs first
// expect: reject
struct I { const int a; };
struct M { struct I i; int b; };
struct O { int c; struct M m; };
int main(void) {
    struct O x = {0}, y = {0};
    x.c = 1;
    x.m.b = 2;
    x = y;
    return x.c;
}
