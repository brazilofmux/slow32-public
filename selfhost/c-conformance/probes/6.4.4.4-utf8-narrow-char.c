// 6.4.4.4p10  a character of UTF-8 past 127 in a char constant: more
// than a char holds, refused as clang refuses it (it was two bytes)
// expect: reject
int c = 'é';
int main(void) { return 0; }
