// 6.4.4.4p11  a char16_t constant of a character past U+FFFF:
// implementation-defined, and refused, as clang refuses it
// expect: reject
int c = u'\U0001F600';
int main(void) { return 0; }
