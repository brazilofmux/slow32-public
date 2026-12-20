/* Adjacent string literals, one of them wide (6.4.5p5): the result is
 * wide, and a character of the unprefixed one past ASCII -- written, or
 * as a universal character name -- is one wide character, where an
 * escape's byte is the unit of that value.  stage08 widened the UTF-8
 * bytes one by one, so L"a" "\u00e9" had the units 0xc3 0xa9; and a
 * u8"x" earlier in the file made a later "x" L"y" an error, the plain
 * "x" having been interned onto the u8 one, prefix and all (selfhost
 * ISSUES-141, the C manual's chapter 15). */
#include <stddef.h>
#include <uchar.h>

static const unsigned w1[] = L"a" "b\u00e9";
static const char16_t w2[] = u"" "é\U0001F600\xc3\xa9";
static const char32_t w3[] = U"" "\xc3\xa9" "é";
static const unsigned w4[] = L"" "\377" "€";

static int same32(const unsigned *a, const unsigned *b, int n)
{
    int i;
    for (i = 0; i < n; i++)
        if (a[i] != b[i])
            return 0;
    return 1;
}

int main(void)
{
    static const unsigned e1[] = { 0x61, 0x62, 0xe9, 0 };
    static const char16_t e2[] = { 0xe9, 0xd83d, 0xde00, 0xc3, 0xa9, 0 };
    static const unsigned e3[] = { 0xc3, 0xa9, 0xe9, 0 };
    static const unsigned e4[] = { 0xff, 0x20ac, 0 };
    const char *u8x = u8"x";
    const unsigned *w5 = (const unsigned *)L"y" "x";
    const char *a = "é", *b = "\xc3\xa9";
    int i;

    if (sizeof w1 != sizeof e1 || !same32(w1, e1, 4))
        return 1;
    if (sizeof w2 != sizeof e2)
        return 2;
    for (i = 0; i < 6; i++)
        if (w2[i] != e2[i])
            return 3;
    if (sizeof w3 != sizeof e3 || !same32(w3, e3, 4))
        return 4;
    if (sizeof w4 != sizeof e4 || !same32(w4, e4, 3))
        return 5;
    if (u8x[0] != 'x' || w5[0] != 'y' || w5[1] != 'x' || w5[2] != 0)
        return 6;
    if (a[0] != b[0] || a[1] != b[1] || a[2] != 0)
        return 7;
    if (sizeof(L"" "\u00e9") != 2 * sizeof(unsigned) || sizeof("" "\u00e9") != 3)
        return 8;
    return 0;
}
