/* A type made stronger than a word by an _Alignas member: every object
 * of it is aligned so, wherever it is (6.7.5p1).  stage08 cc aligned a
 * local, a static or a global only for an _Alignas on its own
 * declaration, and refused a typedef of such a structure, a member's
 * _Alignas being taken for the typedef's (selfhost ISSUES-144). */
#include <stdalign.h>
#include <stdint.h>
#include <string.h>

struct S { char c; alignas(32) int x; };
typedef struct { alignas(16) double d; } T;
struct R { alignas(64) int b; alignas(8) char a; };
union U { char c; alignas(16) short s; };

static char before = 1;
static struct S gs;
struct S ge = { 1, 2 };
static T gt[3];
static int bad;

static void chk(const void *p, int n, int code)
{
    if ((uintptr_t)p % (uintptr_t)n != 0 && bad == 0)
        bad = code;
}

static struct S ret(int v)
{
    struct S s;
    memset(&s, 0, sizeof s);
    s.x = v;
    chk(&s, 32, 1);
    return s;
}

static int byval(struct S s, T t)
{
    chk(&s, 32, 2);
    chk(&t, 16, 3);
    return s.x + (int)t.d;
}

static void vla(int n)
{
    char v[n];
    struct R r;
    union U u;
    T ta[3];
    v[0] = 0;
    chk(&r, 64, 4);
    chk(&u, 16, 5);
    chk(&ta[1], 16, 6);
}

int main(void)
{
    static struct S ls;
    struct R r2;
    T t = { 2.5 };
    struct S s;
    int i;

    chk(&gs, 32, 7);
    chk(&ge, 32, 8);
    chk(&gt[1], 16, 9);
    chk(&ls, 32, 10);
    chk(&r2, 64, 11);
    chk((&(struct S){ 1, 2 }), 32, 12);
    s = ret(7);
    if (byval(s, t) != 9)
        return 20;
    for (i = 1; i < 6; i++)
        vla(i);
    if (sizeof(struct S) != 64 || alignof(T) != 16 || sizeof(struct R) != 64)
        return 21;
    if (alignof(union U) != 16 || sizeof(union U) != 16 || before != 1)
        return 22;
    return bad;
}
