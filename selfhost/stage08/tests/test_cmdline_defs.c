/* -D on cc's command line, as #define: -DNAME is NAME 1 (it was
 * empty); -DNAME=VALUE is VALUE as written, so 010 is octal and
 * 3000000000LL is not cut to an int (the digits were read as a decimal
 * int); -D NAME, with a space, as -I takes a directory; and more than
 * 32 of them (the 33rd was dropped).  run-tests.sh passes the options. */
int main(void) {
#if !ONE
    return 1;
#endif
    if (ONE != 1) return 2;
    if (OCT != 8) return 3;
    if (BIG != 3000000000LL) return 4;
    if (NEG != -5) return 5;
    if (SPACED != 7) return 6;
    if (EMPTY + 0 != 0) return 7;
#ifndef X39
    return 8;
#endif
    if (X39 != 39) return 9;
    return 0;
}
