// 6.4.4.4p9  a hex escape's value must fit the wide type: wchar_t
// expect: reject
int c = L'\x123456789';
int main(void) { return 0; }
