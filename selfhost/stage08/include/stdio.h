/* stdio.h -- the self-hosted library's (also the cross compilers', whose
 * libraries define a subset of it) */
#ifndef _STDIO_H
#define _STDIO_H

#include <stddef.h>

#ifndef NULL
#ifdef __STDC__
#define NULL ((void *)0)    /* as clang's headers have it (7.19p3) */
#else
#define NULL 0              /* stage07, which builds the kit's tools */
#endif
#endif

#define EOF (-1)

#define SEEK_SET 0
#define SEEK_CUR 1
#define SEEK_END 2

typedef struct _file FILE;

/* A stream's wide-character state (runtime/wstdio.c, for both C libraries;
 * each library's FILE has one): its orientation -- 1 wide, -1 byte, 0 not
 * yet (fwide) -- whether a byte function has used it, which makes it byte
 * oriented, and a wide character ungetwc put back. */
struct __s32_wstate {
    int orient;
    int bytes;
    int nback;
    unsigned int back;
};
struct __s32_wstate *__s32_wstate(FILE *stream);

extern FILE *stdin;
extern FILE *stdout;
extern FILE *stderr;
/* macros as well (7.21.1p3): #ifdef stdout holds.  Not for stage07,
 * which builds the kit's tools against these headers: it expands a
 * macro naming itself forever, and does not define __STDC__. */
#ifdef __STDC__
#define stdin stdin
#define stdout stdout
#define stderr stderr
#endif

#define _IOFBF 0
#define _IOLBF 1
#define _IONBF 2
#define BUFSIZ 1024
/* as the clang runtime's <stdio.h> has them: files open at once (the host
 * interface has 128 descriptor slots, shared with sockets and
 * directories), and tmpnam's names */
#define FOPEN_MAX 64
#define L_tmpnam  32
#define TMP_MAX   238328
#define P_tmpdir  "/tmp"

FILE *fopen(const char *path, const char *mode);
FILE *fdopen(int fd, const char *mode);
FILE *freopen(const char *path, const char *mode, FILE *f);
FILE *tmpfile(void);
FILE *open_memstream(char **bufp, size_t *sizep);
int   fclose(FILE *f);
int   fflush(FILE *f);
int   setvbuf(FILE *f, char *buf, int mode, size_t size);
void  setbuf(FILE *f, char *buf);
int   fileno(FILE *f);

size_t fread(void *ptr, size_t size, size_t count, FILE *f);
size_t fwrite(const void *ptr, size_t size, size_t count, FILE *f);
int   fgetc(FILE *f);
int   getc(FILE *f);
int   getchar(void);
int   ungetc(int c, FILE *f);
char *fgets(char *buf, int n, FILE *f);
int   fputc(int c, FILE *f);
int   putc(int c, FILE *f);
int   putchar(int c);
int   fputs(const char *s, FILE *f);
int   puts(const char *s);

/* long, as the standard has them (int and long are one size on SLOW-32
 * but two types, and a program may name these with theirs); the cross
 * compilers' libraries, which share this header, define them with int on
 * machines where long is wider */
#ifdef __LP64__
int   fseek(FILE *f, int offset, int whence);
int   ftell(FILE *f);
#else
int   fseek(FILE *f, long offset, int whence);
long  ftell(FILE *f);
#endif
void  rewind(FILE *f);
typedef long fpos_t;
int   fgetpos(FILE *f, fpos_t *pos);
int   fsetpos(FILE *f, const fpos_t *pos);
int   feof(FILE *f);
int   ferror(FILE *f);
void  clearerr(FILE *f);
void  perror(const char *s);

int   remove(const char *path);
int   rename(const char *oldpath, const char *newpath);

int   printf(const char *fmt, ...);
int   fprintf(FILE *f, const char *fmt, ...);
int   sprintf(char *str, const char *fmt, ...);
int   snprintf(char *buf, size_t size, const char *fmt, ...);
int   sscanf(const char *str, const char *fmt, ...);

#include <stdarg.h>
int   vprintf(const char *fmt, va_list ap);
int   vfprintf(FILE *f, const char *fmt, va_list ap);
int   vsprintf(char *str, const char *fmt, va_list ap);
int   vsnprintf(char *buf, size_t size, const char *fmt, va_list ap);
int   vsscanf(const char *str, const char *fmt, va_list ap);
int   scanf(const char *fmt, ...);
int   fscanf(FILE *f, const char *fmt, ...);
int   vscanf(const char *fmt, va_list ap);
int   vfscanf(FILE *f, const char *fmt, va_list ap);
char *tmpnam(char *s);

/* POSIX: a whole line, the buffer grown to fit */
#ifndef _SSIZE_T_DEFINED
#define _SSIZE_T_DEFINED
typedef int ssize_t;
#endif
ssize_t getline(char **lineptr, size_t *n, FILE *f);
ssize_t getdelim(char **lineptr, size_t *n, int delim, FILE *f);

/* The fd-named functions: the stream functions, reached by descriptor
 * (libc/stdio.c has the history).  The compiler's own diagnostics still
 * use them.  fdseek has LSEEK semantics: it returns the resulting
 * offset, not fseek's 0-on-success.  Test `< 0` for failure. */
int   fdopen_path(const char *path, const char *mode);
int   fdclose(int fd);
int   fdgetc(int fd);
char *fdgets(char *buf, int n, int fd);
int   fdread(const char *buf, int sz, int count, int fd);
int   fdwrite(const char *buf, int sz, int count, int fd);
int   fdseek(int fd, int off, int whence);
int   fdtell(int fd);
int   fdputc(int c, int fd);
int   fdputs(const char *s, int fd);
void  fdputuint(int fd, unsigned int v);

/* the longest path either host opens (Linux's PATH_MAX; the Mac's is
 * 1024), as the clang runtime's <stdio.h> has it */
#define FILENAME_MAX 4096
#endif
