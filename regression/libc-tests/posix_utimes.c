/* utimes: no machine service sets a file's times, and both libraries
 * say so, -1 and ENOSYS.  The self-hosted one returned 0, having done
 * nothing (selfhost ISSUES-143).  No host leg: the host's sets them. */
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <sys/time.h>
#include <unistd.h>

int main(void)
{
    struct timeval tv[2];
    int fd, r;

    fd = open("posix_utimes.tmp", O_WRONLY | O_CREAT | O_TRUNC, 0644);
    close(fd);
    tv[0].tv_sec = 1000000000;
    tv[0].tv_usec = 0;
    tv[1] = tv[0];
    errno = 0;
    r = utimes("posix_utimes.tmp", tv);
    printf("utimes %d %d\n", r, errno == ENOSYS);
    unlink("posix_utimes.tmp");
    return 0;
}
