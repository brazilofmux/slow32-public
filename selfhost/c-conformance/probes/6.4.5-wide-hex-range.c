// 6.4.5p4, 6.4.4.4p9  a hex escape in a u string must fit char16_t
// expect: reject
unsigned short s[] = u"a\x12345";
int main(void) { return s[0] != 97; }
