/* A block of 78,125 statements: the AST optimizer recursed along a
 * list a frame an element, and the compiler ran out of its stack
 * (selfhost ISSUES-145).  A list is walked now. */
#include <stdio.h>

#define S1 s = s + 3;
#define S5 S1 S1 S1 S1 S1
#define S25 S5 S5 S5 S5 S5
#define S125 S25 S25 S25 S25 S25
#define S625 S125 S125 S125 S125 S125
#define S3125 S625 S625 S625 S625 S625
#define S15625 S3125 S3125 S3125 S3125 S3125
#define S78125 S15625 S15625 S15625 S15625 S15625

int main(void)
{
    int s = 0;
    S78125
    printf("%d\n", s);
    return s == 234375 ? 0 : 1;
}
