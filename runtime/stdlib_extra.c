#include <stdlib.h>
#include <errno.h>
#include <stdio.h>
#include <stddef.h>
#include <string.h>

/* qsort, qsort_r and bsearch: qsort.c, shared with the self-hosted library */

// String to long conversion, as the standard has it: the white space
// isspace knows, a 0x that is a prefix only before a hexadecimal digit, a
// value past either end of long clamped there with ERANGE (every digit
// consumed all the same), the end pointer left at the start when nothing
// was converted.  The value is gathered below zero: a negative long has
// one more value than a positive one, so every number that fits can be
// reached that way.
long strtol(const char *nptr, char **endptr, int base) {
    const char *s = nptr;
    const char *after = 0;      // past the last digit taken
    long acc = 0;
    int neg = 0, over = 0;

    if (base != 0 && (base < 2 || base > 36)) {
        errno = EINVAL;
        if (endptr) *endptr = (char *)nptr;
        return 0;
    }

    while (*s == ' ' || (*s >= '\t' && *s <= '\r')) s++;

    if (*s == '-') {
        neg = 1;
        s++;
    } else if (*s == '+') {
        s++;
    }

    if ((base == 0 || base == 16) && s[0] == '0' && (s[1] == 'x' || s[1] == 'X')) {
        int c = s[2];
        if ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) {
            s += 2;
            base = 16;
        }
    }
    if (base == 0) base = (*s == '0') ? 8 : 10;

    long limit = neg ? (-2147483647L - 1) : -2147483647L;
    long multmin = limit / base;

    for (;; s++) {
        int digit;
        if (*s >= '0' && *s <= '9') {
            digit = *s - '0';
        } else if (*s >= 'a' && *s <= 'z') {
            digit = *s - 'a' + 10;
        } else if (*s >= 'A' && *s <= 'Z') {
            digit = *s - 'A' + 10;
        } else {
            break;
        }
        if (digit >= base) break;

        if (!over) {
            if (acc < multmin) {
                over = 1;
            } else {
                acc *= base;
                if (acc < limit + digit) over = 1;
                else acc -= digit;
            }
        }
        after = s + 1;
    }

    if (endptr) *endptr = (char *)(after ? after : nptr);
    if (over) {
        errno = ERANGE;
        return neg ? limit : -limit;
    }
    return neg ? acc : -acc;
}

// strtoul is now in convert_extra.c

// Division functions
// Types are already defined in stdlib.h

div_t div(int numer, int denom) {
    div_t result;
    result.quot = numer / denom;
    result.rem = numer % denom;
    return result;
}

ldiv_t ldiv(long numer, long denom) {
    ldiv_t result;
    result.quot = numer / denom;
    result.rem = numer % denom;
    return result;
}

lldiv_t lldiv(long long numer, long long denom) {
    lldiv_t result;
    result.quot = numer / denom;
    result.rem = numer % denom;
    return result;
}

/* assert()'s failure path (include/assert.h); the message is what the
 * macro printed itself before. */
void __s32_assert_fail(const char *expr, const char *file, int line) {
    fprintf(stderr, "Assertion failed: %s, file %s, line %d\n", expr, file, line);   /* old objects' entry; <assert.h> calls __s32_assert_func */
    abort();
}
