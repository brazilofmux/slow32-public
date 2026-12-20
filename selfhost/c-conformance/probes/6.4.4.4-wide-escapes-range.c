// 6.4.4.4p9  wide escapes take the wide type's range: octal 777 in a
// char16_t, eight hex digits in a wchar_t, leading zeros free
#include <stdio.h>
int main(void)
{
    unsigned short s[] = u"\777\xffff";
    unsigned w[] = L"\xffffffff\x00000000041";
    printf("%d %u %u\n", (int)u'\777', (unsigned)L'\xffffffff', (unsigned)U'\x0000000041');
    printf("%u %u %u %u\n", s[0], s[1], w[0], w[1]);
    printf("%u %u\n", (unsigned)L'é', (unsigned)u'€');
    return 0;
}
