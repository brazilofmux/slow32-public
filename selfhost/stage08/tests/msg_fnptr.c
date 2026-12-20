/* 6.5.16.1p1: pointers to compatible function types */
int none(void) { return 0; }
int (*fp)(int) = none;
