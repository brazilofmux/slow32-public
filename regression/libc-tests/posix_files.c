/* HOSTLEG -- the POSIX file and directory calls both libraries have:
 * open's flags, read, write, lseek, ftruncate, fstat and stat, access,
 * rename, opendir and readdir, chdir and getcwd, unlink, rmdir, and the
 * errno of each failure, held to the host's (the C manual's chapter
 * 17).  The names of the files are this test's own. */
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static const char *ename(int e)
{
    switch (e) {
    case EEXIST: return "EEXIST";
    case ENOENT: return "ENOENT";
    case EBADF: return "EBADF";
    case EINVAL: return "EINVAL";
    case ENOTEMPTY: return "ENOTEMPTY";
    case ERANGE: return "ERANGE";
    case EPERM: return "EPERM";
    case EISDIR: return "EISDIR";
    case ENOTDIR: return "ENOTDIR";
    default: return "other";
    }
}

static void e(const char *what, int r)
{
    printf("%s: %d %s\n", what, r, r < 0 ? ename(errno) : "-");
}

static int cmp(const void *a, const void *b) { return strcmp(*(char **)a, *(char **)b); }

int main(void)
{
    char buf[256], cwd[512];
    int fd, n;
    struct stat st;
    rmdir("posix_files_d/sub"); unlink("posix_files_d/f.txt"); unlink("posix_files_d/g.txt"); rmdir("posix_files_d");
    e("mkdir", mkdir("posix_files_d", 0755));
    e("mkdir again", mkdir("posix_files_d", 0755));
    e("mkdir sub", mkdir("posix_files_d/sub", 0755));
    fd = open("posix_files_d/f.txt", O_WRONLY | O_CREAT | O_TRUNC, 0644);
    printf("fd>2 %d\n", fd > 2);
    e("write", write(fd, "hello, world\n", 13));
    e("close", close(fd));
    e("close again", close(fd));
    e("open excl", open("posix_files_d/f.txt", O_WRONLY | O_CREAT | O_EXCL, 0644));
    e("open missing", open("posix_files_d/none", O_RDONLY));
    fd = open("posix_files_d/f.txt", O_RDWR);
    e("lseek end", lseek(fd, 0, SEEK_END));
    e("lseek 7", lseek(fd, 7, SEEK_SET));
    n = read(fd, buf, sizeof buf); buf[n > 0 ? n : 0] = 0;
    printf("read %d [%s]\n", n, buf);
    e("read eof", read(fd, buf, 10));
    e("lseek neg", lseek(fd, -100, SEEK_CUR));
    e("ftruncate", ftruncate(fd, 5));
    e("fstat", fstat(fd, &st));
    printf("size %lld reg %d dir %d mode %o\n", (long long)st.st_size, S_ISREG(st.st_mode), S_ISDIR(st.st_mode), (unsigned)(st.st_mode & 0777));
    close(fd);
    fd = open("posix_files_d/f.txt", O_WRONLY | O_APPEND);
    write(fd, "!!", 2); lseek(fd, 0, SEEK_SET); write(fd, "?", 1); close(fd);
    fd = open("posix_files_d/f.txt", O_RDONLY); n = read(fd, buf, 100); buf[n] = 0; close(fd); printf("append [%s]\n", buf);
    e("stat dir", stat("posix_files_d/sub", &st)); printf("dir %d\n", S_ISDIR(st.st_mode));
    e("stat none", stat("posix_files_d/none", &st));
    e("access r", access("posix_files_d/f.txt", R_OK));
    e("access none", access("posix_files_d/none", F_OK));
    e("write to ro", (fd = open("posix_files_d/f.txt", O_RDONLY), n = write(fd, "x", 1), close(fd), n));
    e("read bad fd", read(99, buf, 1));
    e("rename", rename("posix_files_d/f.txt", "posix_files_d/g.txt"));
    DIR *d = opendir("posix_files_d");
    char *names[10]; int k = 0; struct dirent *de;
    while ((de = readdir(d)) && k < 10) names[k++] = strdup(de->d_name);
    closedir(d);
    qsort(names, k, sizeof *names, cmp);
    for (int i = 0; i < k; i++) printf("<%s>", names[i]); printf("\n");
    printf("opendir none %d %s\n", opendir("posix_files_d/none") == NULL, ename(errno));
    e("rmdir nonempty", rmdir("posix_files_d"));
    getcwd(cwd, sizeof cwd);
    e("chdir", chdir("posix_files_d/sub"));
    getcwd(buf, sizeof buf);
    printf("cwd ends %s\n", strrchr(buf, '/'));
    FILE *f = fopen("../g.txt", "r"); printf("relative fopen %d\n", f != NULL); if (f) fclose(f);
    e("chdir back", chdir(cwd));
    e("getcwd small", getcwd(buf, 2) ? 0 : -1);
    e("unlink", unlink("posix_files_d/g.txt"));
    e("unlink again", unlink("posix_files_d/g.txt"));
    e("rmdir sub", rmdir("posix_files_d/sub"));
    e("rmdir", rmdir("posix_files_d"));
    printf("isatty %d pid>0 %d\n", isatty(99), getpid() > 0);
    return 0;
}
