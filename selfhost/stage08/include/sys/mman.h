/* sys/mman.h -- s12cc-compatible stub
 *
 * Just enough of POSIX mman to declare what dbt's block-cache uses.
 * Implementation in libc_a64/syscalls.c (TODO: add the actual syscalls).
 */
#ifndef _SYS_MMAN_H
#define _SYS_MMAN_H

#include <stddef.h>

/* The cross compilers' libraries only (libc_x64, libc_a64), for the
 * DBT they build: SLOW-32's has none, and a program for it that asked
 * would compile and then fail to link (selfhost ISSUES-143). */
#ifndef __SLOW32__
/* Linux protection bits — match the kernel ABI. */
#define PROT_NONE  0x0
#define PROT_READ  0x1
#define PROT_WRITE 0x2
#define PROT_EXEC  0x4

/* Linux flags (subset). */
#define MAP_SHARED    0x01
#define MAP_PRIVATE   0x02
#define MAP_FIXED     0x10
#define MAP_ANONYMOUS 0x20
#define MAP_ANON      MAP_ANONYMOUS

#define MAP_FAILED ((void *)-1)

void *mmap(void *addr, size_t length, int prot, int flags, int fd, long offset);
int   munmap(void *addr, size_t length);
int   mprotect(void *addr, size_t len, int prot);
#endif

#endif
