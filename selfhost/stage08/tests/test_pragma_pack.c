/* #pragma pack, as clang lays it out (C manual appendix B; selfhost
 * ISSUES-147): it was skipped, and a packed structure had one layout
 * here and another in clang.  Each number below is clang's.  Under any
 * pack a bit-field takes the next bit, so a 32-bit one can lie in five
 * bytes; a field is read and written only through its own bytes. */
#include <stddef.h>
#include <string.h>

#pragma pack(1)
struct P1 { char c; int i; short s; double d; };
struct Z1 { char a; int : 0; char b; };
struct B5 { char c : 7; int v : 32; };          /* v in bytes 0..4 */
struct B3 { int a : 20; };                      /* 3 bytes */
struct G3 { struct B3 t; char sentinel; };
struct Pt { char c; int *p; short s; int *q; };
#pragma pack(push, outer, 2)
struct P2 { char c; int i; };
#pragma pack(push, 4)
struct P4 { char c; double d; };
#pragma pack(pop, outer)
struct P1b { char c; int i; };                  /* pack(1) again */
#pragma pack()
struct P0 { char c; int i; };

#define DO_PRAGMA(x) _Pragma(#x)
#define PACK(n) DO_PRAGMA(pack(push, n))
PACK(1)
struct Pm { char c; short s; };
#pragma pack(pop)

union U2 { int : 15; char c; };                 /* 2 bytes, aligned 1 */

int x = 7, y = 9;
#pragma pack(1)
struct Pt gp = { 1, &x, 2, &y };
struct B5 gb = { -3, -123456789 };
#pragma pack()

int main(void) {
    struct B5 v;
    struct G3 g;
    unsigned char *b = (unsigned char *)&v;
    if (sizeof(struct P1) != 15 || _Alignof(struct P1) != 1) return 1;
    if (offsetof(struct P1, i) != 1 || offsetof(struct P1, s) != 5 || offsetof(struct P1, d) != 7) return 2;
    if (sizeof(struct Z1) != 5 || offsetof(struct Z1, b) != 4) return 3;
    if (sizeof(struct B5) != 5 || sizeof(struct B3) != 3) return 4;
    if (sizeof(struct P2) != 6 || _Alignof(struct P2) != 2) return 5;
    if (sizeof(struct P4) != 12 || offsetof(struct P4, d) != 4) return 6;
    if (sizeof(struct P1b) != 5 || sizeof(struct P0) != 8) return 7;
    if (sizeof(struct Pm) != 3 || sizeof(union U2) != 2 || _Alignof(union U2) != 1) return 8;
    if (sizeof(struct Pt) != 11 || *gp.p != 7 || *gp.q != 9 || gp.s != 2) return 9;
    if (gb.c != -3 || gb.v != -123456789) return 10;
    memset(&v, 0, sizeof v);
    v.v = 0x12345678;
    /* 0x12345678 << 7: 00 3c 2b 1a 09 */
    if (b[0] != 0x00 || b[1] != 0x3c || b[2] != 0x2b || b[3] != 0x1a || b[4] != 0x09) return 11;
    v.c = -1;
    if (b[0] != 0x7f || v.v != 0x12345678) return 12;
    v.v += 1;
    v.v ^= 0x100;
    if (v.v != 0x12345779 || v.c != -1) return 13;
    if (v.v++ != 0x12345779 || --v.v != 0x12345779) return 14;
    memset(&v, 0xff, sizeof v);
    v.v = 0;
    if (b[0] != 0x7f || b[1] || b[2] || b[3] || b[4] != 0x80) return 15;
    memset(&g, 0, sizeof g);
    g.sentinel = 0x5a;
    g.t.a = -1;
    if (g.sentinel != 0x5a || g.t.a != -1) return 16;
    g.t.a += 5;
    if (g.sentinel != 0x5a || g.t.a != 4) return 17;
    return 0;
}
