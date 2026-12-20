// 6.4.5p5  a byte that is no UTF-8 character in a wide literal: refused,
// as clang refuses it (it was taken as the code point of its value)
// expect: reject
unsigned w[] = L"café";
int main(void) { return 0; }
