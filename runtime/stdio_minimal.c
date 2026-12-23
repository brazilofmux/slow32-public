// Minimal stdio functions needed for basic operation

#include <stdio.h>

extern int putchar(int c);

// Static stream objects (minimal: only fd matters for debug runtime)
static FILE _stdout = { .fd = 1, .ungetc_char = -1 };
static FILE _stderr = { .fd = 2, .ungetc_char = -1 };

FILE *stdout = &_stdout;
FILE *stderr = &_stderr;
FILE *stdin = (FILE *)0;  // Not supported in debug runtime

int puts(const char *s) {
    while (*s) {
        putchar(*s++);
    }
    putchar('\n');
    return 0;
}

int fputc(int c, FILE *stream) {
    // Debug runtime just outputs everything via DEBUG instruction
    (void)stream;
    putchar(c);
    return (unsigned char)c;
}

int putc(int c, FILE *stream) {
    return fputc(c, stream);
}

int fputs(const char *s, FILE *stream) {
    (void)stream;
    while (*s) {
        putchar(*s++);
    }
    return 0;
}

size_t fwrite(const void *ptr, size_t size, size_t nmemb, FILE *stream) {
    // Debug runtime outputs everything character by character
    (void)stream;
    const unsigned char *p = (const unsigned char *)ptr;
    size_t total = size * nmemb;
    for (size_t i = 0; i < total; i++) {
        putchar(p[i]);
    }
    return nmemb;
}

int fflush(FILE *stream) {
    (void)stream;
    return 0;  // Nothing to flush in debug mode
}