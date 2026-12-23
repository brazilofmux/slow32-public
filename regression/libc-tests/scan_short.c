/* %5c with fewer than five characters left is a matching failure, and only
 * the end met before any character an input failure (C11 7.21.6.2p9-10).
 * macOS and glibc store what there is and return 1, so this has a .expect. */
#include <stdio.h>
int main(void) {
    char c[8];
    int r, n = -1;
    r = sscanf("pq", "%5c%n", c, &n); printf("%d %d\n", r, n);
    r = sscanf("", "%5c%n", c, &n); printf("%d %d\n", r, n);
    r = sscanf("7pq", "%*d%5c%n", c, &n); printf("%d %d\n", r, n);
    r = sscanf("pqrst", "%5c%n", c, &n); printf("%d %d %.5s\n", r, n, c);
    return 0;
}
