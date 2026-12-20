/* HOSTLEG -- output to a stream opened for reading only is a write
 * error, said by the call that makes it: EOF from fputc and fputs, 0 from
 * fwrite, a negative count from fprintf, and the error indicator set
 * (7.21.7.3p3, 7.21.6.1p14).  Both libraries put the bytes in the
 * buffer and reported success; only the flush that followed failed.  And
 * sprintf has no limit: 65536 bytes was one, the rest dropped while the
 * count said they were there. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void)
{
    const char *p = "stdio_readonly.tmp";
    FILE *f = fopen(p, "w");
    int c;
    fputs("abc", f);
    fclose(f);

    f = fopen(p, "r");
    printf("getc %c\n", getc(f));
    printf("fputc %d\n", fputc('x', f) == EOF);
    printf("fputs %d\n", fputs("yz", f) == EOF);
    printf("fwrite %d\n", (int)fwrite("q", 1, 1, f));
    printf("fprintf %d\n", fprintf(f, "%d", 5) < 0);
    printf("ferror %d\n", ferror(f) != 0);
    clearerr(f);
    while ((c = getc(f)) != EOF) ;        /* to the end: the buffer is empty */
    printf("at end fputc %d ferror %d\n", fputc('w', f) == EOF, ferror(f) != 0);
    printf("fflush %d\n", fflush(f));
    fclose(f);

    f = fopen(p, "r");
    printf("file [");
    while ((c = getc(f)) != EOF) putchar(c);
    printf("]\n");
    fclose(f);
    remove(p);

    char *big = malloc(100001);
    int n = sprintf(big, "%70000d|%s", 7, "end");
    printf("sprintf %d %d [%s]\n", n, (int)strlen(big), big + 69998);
    free(big);
    return 0;
}
