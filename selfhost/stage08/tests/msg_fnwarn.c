#include <stdarg.h>

_Noreturn void stop(int code)
{
    if (code)
        return;
}

int first(int n, ...)
{
    va_list ap;
    int c;
    va_start(ap, n);
    c = va_arg(ap, char);
    va_end(ap);
    return c;
}

static int missing(void);

int use(void)
{
    return missing();
}
