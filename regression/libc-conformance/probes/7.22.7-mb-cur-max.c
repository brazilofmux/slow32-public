/* 7.22p3 MB_CUR_MAX: positive, no more than MB_LEN_MAX, in the C locale
 * and in a UTF-8 one (MB_LEN_MAX was 1 while C.UTF-8's MB_CUR_MAX was 4:
 * selfhost ISSUES-141) */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <limits.h>
#include <locale.h>

int main(void) {
    printf("%d %d\n", MB_CUR_MAX >= 1, MB_CUR_MAX <= MB_LEN_MAX);
    if (setlocale(LC_CTYPE, "C.UTF-8") || setlocale(LC_CTYPE, "en_US.UTF-8"))
        printf("%d %d\n", MB_CUR_MAX >= 1, MB_CUR_MAX <= MB_LEN_MAX);
    return 0;
}
