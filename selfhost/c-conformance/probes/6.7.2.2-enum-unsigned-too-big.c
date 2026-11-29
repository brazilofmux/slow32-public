// 6.7.2.2p2  0x80000000 is an unsigned int, 2147483648, which int cannot represent
// expect: reject
enum e { HALF = 0x80000000 };
int main(void) { return 0; }
