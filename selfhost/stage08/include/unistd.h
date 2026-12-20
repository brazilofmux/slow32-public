/* unistd.h -- s12cc-compatible stub
 *
 * Just the bits of POSIX unistd that dbt and other tools actually use.
 */
#ifndef _UNISTD_H
#define _UNISTD_H

#ifndef NULL
#ifdef __STDC__
#define NULL ((void *)0)    /* as clang's headers have it (7.19p3) */
#else
#define NULL 0              /* stage07, which builds the kit's tools */
#endif
#endif

#define STDIN_FILENO  0
#define STDOUT_FILENO 1
#define STDERR_FILENO 2

#include <stddef.h>
#include <sys/types.h>

#define _SC_PAGESIZE     30
#define _SC_PAGE_SIZE    _SC_PAGESIZE
#define _SC_CLK_TCK      2

int   read(int fd, void *buf, int len);
int   write(int fd, const void *buf, int len);
int   close(int fd);
int   lseek(int fd, int offset, int whence);
void  _exit(int code);
long  sysconf(int name);
/* posix_env.c: a guest has no users; the host name is the machine's */
uid_t getuid(void);
uid_t geteuid(void);
gid_t getgid(void);
gid_t getegid(void);
int gethostname(char *name, size_t len);
int   getpid(void);
int   isatty(int fd);
int   unlink(const char *path);
unsigned int sleep(unsigned int seconds);
int   usleep(unsigned int usec);

int access(const char *path, int mode);
int ftruncate(int fd, int length);
/* access() modes, as the MMIO host takes them */
#define F_OK 0
#define X_OK 1
#define W_OK 2
#define R_OK 4
int chdir(const char *path);
int rmdir(const char *path);
char *getcwd(char *buf, unsigned long size);   /* size_t */
int fsync(int fd);
int getpid(void);
int isatty(int fd);

/* Command-line options (runtime/getopt.c); <getopt.h> has the long ones */
extern char *optarg;
extern int optind, opterr, optopt;
int getopt(int argc, char *const argv[], const char *optstring);
#endif
