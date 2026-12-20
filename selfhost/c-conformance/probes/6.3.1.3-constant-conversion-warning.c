// 6.3.1.3p3  a constant converted to a narrower type that changes its
// value is warned of; to a type as wide, only its sign changes, and not
// (clang's -Wconstant-conversion and -Wsign-conversion)
// expect: warnings
#include <stdio.h>
int main(void)
{
    int a = 4294967295u;
    int b = (unsigned)-2;
    char c = 255;
    short d = 70000;
    printf("%d %d %d %d\n", a, b, c, d);
    return 0;
}
