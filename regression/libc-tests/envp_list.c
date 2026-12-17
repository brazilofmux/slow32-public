/* The environment as a list (__slow32_get_environ), and a list that follows
 * setenv through __env_vector.  Prints nothing of what the host's holds. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

char **__slow32_get_environ(void);
extern char ***__env_vector;
static char **list;

static int find(const char *name) {
    size_t n = strlen(name);
    int seen = 0;
    for (char **e = list; *e; e++)
        if (strncmp(*e, name, n) == 0 && (*e)[n] == '=') seen++;
    return seen;
}

int main(void) {
    int n = 0, odd = 0, wrong = 0;
    list = __slow32_get_environ();
    __env_vector = &list;
    printf("once %d\n", __slow32_get_environ() == list);
    for (char **e = list; *e; e++, n++) {
        char name[256];
        char *eq = strchr(*e, '=');
        if (!eq || eq == *e || eq - *e > 255) { odd++; continue; }
        memcpy(name, *e, (size_t)(eq - *e));
        name[eq - *e] = 0;
        char *v = getenv(name);
        if (!v || strcmp(v, eq + 1) != 0) wrong++;
    }
    printf("some %d odd %d wrong %d\n", n > 0, odd, wrong);
    printf("TZ %d S32_LIST %d\n", find("TZ"), find("S32_LIST"));
    setenv("S32_LIST", "a", 1);
    setenv("S32_LIST", "b", 1);
    printf("S32_LIST %d\n", find("S32_LIST"));
    setenv("TZ", "UTC0", 1);
    printf("TZ %d\n", find("TZ"));
    unsetenv("TZ");
    unsetenv("S32_LIST");
    printf("TZ %d S32_LIST %d\n", find("TZ"), find("S32_LIST"));
    for (n = 0; list[n]; n++) ;
    printf("still some %d\n", n > 0);
    return 0;
}
