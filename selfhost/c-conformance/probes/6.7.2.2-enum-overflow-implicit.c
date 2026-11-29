// 6.7.2.2p2-3  an enumerator without = is the previous one plus one, which must still fit in int
// expect: reject
enum e { TOP = 2147483647, PAST };
int main(void) { return 0; }
