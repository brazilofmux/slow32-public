/* freopen with no name changes a stream's mode (7.21.5.4p3, its
 * changes implementation-defined): to one that asks no access the
 * stream lacks, at the file's start, "w" emptying it; "a", "x" and more
 * access refused, the stream left open.  The kit closed the stream, and
 * lost stdin to freopen(NULL, "rb", stdin); the runtime said yes to
 * every change and made none.  Not HOSTLEG: hosts choose otherwise. */
#include <stdio.h>
#include <string.h>

static void show(const char *name)
{
    FILE *f = fopen(name, "rb");
    int c;
    printf("[");
    while (f && (c = getc(f)) != EOF) putchar(c);
    printf("]\n");
    if (f) fclose(f);
}

int main(void)
{
    FILE *f, *g;
    char b[16];
    {
        int ri = freopen(NULL, "rb", stdin) == stdin, wo = freopen(NULL, "wb", stdout) == stdout;
        printf("stdin rb %d stdout wb %d\n", ri, wo);
    }
    printf("stdin: %s", fgets(b, sizeof b, stdin));
    printf("stdout w+ %d\n", freopen(NULL, "w+", stdout) != 0);
    f = fopen("reopen_mode.tmp", "w"); fputs("hello", f); fclose(f);
    f = fopen("reopen_mode.tmp", "r"); getc(f); getc(f);
    printf("r -> w: %d\n", freopen(NULL, "w", f) != 0);
    printf("r -> rb: %d at %c\n", freopen(NULL, "rb", f) == f, getc(f));
    fclose(f);
    f = fopen("reopen_mode.tmp", "r+"); getc(f);
    g = freopen(NULL, "r", f); printf("r+ -> r: %d at %c, write %d\n", g == f, getc(f), fputc('x', f));
    fclose(f);
    f = fopen("reopen_mode.tmp", "r+");
    g = freopen(NULL, "w+", f); printf("r+ -> w+: %d, read %d\n", g == f, getc(f));
    fputs("bye", f); fseek(f, 0, SEEK_SET); printf("then %s\n", fgets(b, sizeof b, f));
    printf("-> a: %d\n", freopen(NULL, "a", f) != 0);
    printf("-> wx: %d\n", freopen(NULL, "wx", f) != 0);
    printf("still open: %d\n", fseek(f, 0, SEEK_SET) == 0 && getc(f) == 'b');
    fclose(f);
    show("reopen_mode.tmp");
    remove("reopen_mode.tmp");
    return 0;
}
