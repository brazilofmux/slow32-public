/* A block-scope array whose dimension begins with a number: the VLA
 * look-ahead read [ number ] without parsing and took the number even
 * when more followed, so [16 / 2] was parsed as [/ 2], an error.  Each
 * size here is checked, and the VLAs must still be VLAs. */
static int vla(int n) {
    int a[16 * n];
    int b[2 + n * 3];
    int c[3 - n];
    a[0] = 1;
    b[0] = 2;
    c[0] = 3;
    return (int)(sizeof a / sizeof a[0]) * 10000 +
           (int)(sizeof b / sizeof b[0]) * 100 +
           (int)(sizeof c / sizeof c[0]) + a[0] + b[0] + c[0] - 6;
}

int main(void) {
    int d[16 / 2];
    int m[16 % 3];
    int l[16 << 1];
    int r[16 >> 1];
    int o[16 | 1];
    int x[16 ^ 1];
    int p[16 + 1];
    int s[16 - 1];
    int t[16 * 2];
    int q[16 & 23];
    int g[4][16 / 2];
    int k[16 / 2 + 1] = {0};
    d[7] = 7;
    if (d[7] != 7) return 1;
    if (sizeof d != 8 * sizeof(int)) return 2;
    if (sizeof m != 1 * sizeof(int)) return 3;
    if (sizeof l != 32 * sizeof(int)) return 4;
    if (sizeof r != 8 * sizeof(int)) return 5;
    if (sizeof o != 17 * sizeof(int)) return 6;
    if (sizeof x != 17 * sizeof(int)) return 7;
    if (sizeof p != 17 * sizeof(int)) return 8;
    if (sizeof s != 15 * sizeof(int)) return 9;
    if (sizeof t != 32 * sizeof(int)) return 10;
    if (sizeof q != 16 * sizeof(int)) return 11;
    if (sizeof g != 32 * sizeof(int)) return 12;
    if (sizeof k != 9 * sizeof(int) || k[8] != 0) return 13;
    if (vla(2) != 320801) return 15;
    return 0;
}
