/* The host's environment as a list, NAME=value each and NULL after the
 * last, fetched once and kept: the clang runtime's function of the same
 * name (runtime/envp_mmio.c).  getenv asks for one name at a time
 * (posix_proc.c) and a program that only does that links none of this.
 *
 * There is no environ here, which a constructor would have to fill.  A
 * program that wants the list to follow setenv points __env_vector at its
 * own char ** holding this one (runtime/posix_env.c). */
#include <stdlib.h>
#include <string.h>

unsigned char *__s32_mmio_data(void);
int s32_mmio_request(unsigned int opcode, unsigned int length,
                     unsigned int offset, unsigned int status);

#define MMIO_OP_ENVP_INFO  0x62
#define MMIO_OP_ENVP_DATA  0x63
#define ENVP_INFO_SIZE     16
#define ENVP_CHUNK         32768

static char *envp_none[1];
static char **envp_list;

static char **envp_fetch(void) {
    int info[4];
    int count, total, done, n, i, at;
    char *blob;
    char **list;

    if (s32_mmio_request(MMIO_OP_ENVP_INFO, ENVP_INFO_SIZE, 0, 0) != 0) return envp_none;
    memcpy(info, __s32_mmio_data(), ENVP_INFO_SIZE);
    count = info[0];
    total = info[1];
    if (count <= 0 || total <= 0) return envp_none;
    blob = malloc(total + 1);
    list = malloc((count + 1) * sizeof(char *));
    if (!blob || !list) { free(blob); free(list); return envp_none; }
    for (done = 0; done < total; done += n) {
        n = total - done > ENVP_CHUNK ? ENVP_CHUNK : total - done;
        if (s32_mmio_request(MMIO_OP_ENVP_DATA, n, 0, done) != 0) {
            free(blob);
            free(list);
            return envp_none;
        }
        memcpy(blob + done, __s32_mmio_data(), n);
    }
    blob[total] = 0;
    for (i = 0, at = 0; i < count && at < total; i++) {
        list[i] = blob + at;
        at += (int)strlen(blob + at) + 1;
    }
    list[i] = NULL;
    return list;
}

char **__slow32_get_environ(void) {
    if (!envp_list) envp_list = envp_fetch();
    return envp_list;
}
