# Time, Signals and Non-Local Jumps

This chapter covers three headers:
- `<time.h>` (7.27) reads the clocks, and converts times between
  their forms.
- `<signal.h>` (7.14) handles signals, the events that interrupt a
  program.
- `<setjmp.h>` (7.13) jumps out of a function to a place set earlier,
  past the returns between.

## Time

The calendar time is a `time_t`, a `long long`: the count of seconds
since 1970-01-01 00:00:00 UTC, the epoch, leap seconds aside.  Being
64 bits, it outlasts 2038 by some 292 billion years.
- `time(&t)` returns the time, and stores it in `t` unless the
  pointer is null.
- `difftime(t1, t0)` returns `t1 - t0` in seconds, as a `double`.
- `timespec_get(&ts, TIME_UTC)` fills a `struct timespec` with the
  time to the nanosecond: `tv_sec`, a `time_t`, and `tv_nsec`, a `long`
  under 1,000,000,000.  It returns `TIME_UTC`, or 0 for any other base.

The time is the host's clock, which the emulator reads at each call.

`clock()` returns the processor time the program has used, in units
of `CLOCKS_PER_SEC`, which is 1,000,000.  A `clock_t` is an
`unsigned long`, 32 bits, so the count wraps after 4,295 seconds, a
little over 71 minutes.  Under `libc_debug`, which has no host
services, `clock` returns `(clock_t)-1`, C's answer when the time is
not available.

```{.c .run}
#include <stdio.h>
#include <time.h>

int main(void)
{
    struct timespec ts;
    time_t t0, t1;
    clock_t c0, c1;
    volatile double x = 0;
    long i;

    t0 = time(NULL);
    c0 = clock();
    for (i = 0; i < 2000000; i++)
        x += i;
    c1 = clock();
    time(&t1);
    printf("%d %d\n", t1 >= t0, c1 > c0);
    printf("%.0f\n", difftime(t0 + 90, t0));
    printf("%d %d\n", timespec_get(&ts, TIME_UTC) == TIME_UTC,
           ts.tv_nsec >= 0 && ts.tv_nsec < 1000000000);
    printf("%zu %zu\n", sizeof(time_t), sizeof(clock_t));
    return 0;
}
```

```{.output}
1 1
90
1 1
8 4
```

## Broken-down time

A `struct tm` holds a time in its parts.  The members C names come
first, then two that glibc and the BSDs add:

| Member | Holds | Range |
|---|---|---|
| `tm_sec` | seconds after the minute | 0-60 |
| `tm_min` | minutes after the hour | 0-59 |
| `tm_hour` | hours since midnight | 0-23 |
| `tm_mday` | day of the month | 1-31 |
| `tm_mon` | months since January | 0-11 |
| `tm_year` | years since 1900 | |
| `tm_wday` | days since Sunday | 0-6 |
| `tm_yday` | days since January 1 | 0-365 |
| `tm_isdst` | daylight saving time | > 0 in effect, 0 not, < 0 unknown |
| `tm_gmtoff` | seconds east of UTC | |
| `tm_zone` | the zone's abbreviation | |

`gmtime` converts a `time_t` to UTC, and `localtime` to local time.
Both return a pointer to one static `struct tm`, which the next call
of either overwrites.  The calendar is the Gregorian, carried back
before 1582.  A time whose year does not fit `tm_year`, an `int`, gives
a null pointer and `EOVERFLOW`.

Local time is the host's.  The emulator asks the host for the zone in
effect at each instant, by the `TZ` variable or the host's setting, so
daylight saving time and the zone's history come from the host's
tables.  Without host services, local time is UTC.

`mktime` goes the other way: it takes a local time, brings each field
into its range, fills in `tm_wday` and `tm_yday`, and returns the
`time_t`.  Fields out of range carry into the next: the 32nd of
January is the 1st of February, and minute -1 is the last of the hour
before.  `tm_isdst` says how to read the time:
- A negative value asks `mktime` to find out.  A local time the
  clocks pass twice, when they go back, is the first.
- Zero or positive says which.  A local time read as daylight time
  where the zone keeps standard time is taken at the daylight offset
  the zone uses in the summer, so it comes out an hour earlier
  (footnote 320).  A zone that never keeps daylight time, or not within
  a year of the date, takes it as it is.

A time that cannot be represented gives `(time_t)-1`.

```{.c .run env="TZ=America/New_York"}
#include <stdio.h>
#include <time.h>

static void show(const struct tm *tm)
{
    printf("%d-%02d-%02d %02d:%02d:%02d wday %d yday %d dst %d\n",
           tm->tm_year + 1900, tm->tm_mon + 1, tm->tm_mday,
           tm->tm_hour, tm->tm_min, tm->tm_sec, tm->tm_wday,
           tm->tm_yday, tm->tm_isdst);
}

int main(void)
{
    time_t t = 1700000000;
    struct tm tm = { 0 };

    show(gmtime(&t));
    show(localtime(&t));
    tm.tm_year = 124;                   /* 2024 */
    tm.tm_mon = 1;                      /* February */
    tm.tm_mday = 30;                    /* ... the 30th */
    tm.tm_hour = 25;
    tm.tm_min = -1;
    tm.tm_isdst = -1;
    t = mktime(&tm);
    printf("%lld ", (long long)t);
    show(&tm);
    tm.tm_mon = 6;
    tm.tm_mday = 4;
    tm.tm_hour = 12;
    tm.tm_min = 0;
    tm.tm_isdst = -1;
    mktime(&tm);
    show(&tm);
    return 0;
}
```

```{.output}
2023-11-14 22:13:20 wday 2 yday 317 dst 0
2023-11-14 17:13:20 wday 2 yday 317 dst 0
1709359140 2024-03-02 00:59:00 wday 6 yday 61 dst 0
2024-07-04 12:00:00 wday 4 yday 185 dst 1
```

2024 is a leap year, so the 30th of February is the 1st of March, and
hour 25 less a minute the next day at 00:59.

## Formatting times

`asctime` writes a `struct tm` in the form of C's sample code, 26
bytes with the newline and the null, into a static buffer that the next
call overwrites.  `ctime(&t)` is `asctime(localtime(&t))`.  A year past
9999, or a field out of its range, is undefined behaviour in
`asctime`.

`strftime(s, max, format, tm)` writes the time as the format says, as
`printf` writes numbers, and returns the number of characters it wrote
without the null.  If they and the null do not fit in `max` bytes it
returns 0, and the array's contents are indeterminate.  The conversions
are C's:

| Conversion | Gives | Conversion | Gives |
|---|---|---|---|
| `%a` `%A` | weekday, short and full | `%b` `%h` `%B` | month, short and full |
| `%c` | `%a %b %e %H:%M:%S %Y` | `%C` | century, 00-99 |
| `%d` | day, 01-31 | `%D` | `%m/%d/%y` |
| `%e` | day, space-padded | `%F` | `%Y-%m-%d` |
| `%g` `%G` | ISO 8601 week-based year | `%H` `%I` | hour, 00-23 and 01-12 |
| `%j` | day of the year, 001-366 | `%m` | month, 01-12 |
| `%M` | minute, 00-59 | `%n` `%t` | newline and tab |
| `%p` | `AM` or `PM` | `%r` | `%I:%M:%S %p` |
| `%R` | `%H:%M` | `%S` | second, 00-60 |
| `%T` | `%H:%M:%S` | `%u` | weekday, Monday 1 to Sunday 7 |
| `%U` | week of the year from Sunday, 00-53 | `%V` | ISO 8601 week, 01-53 |
| `%w` | weekday, Sunday 0 to Saturday 6 | `%W` | week of the year from Monday |
| `%x` | `%m/%d/%y` | `%X` | `%H:%M:%S` |
| `%y` | year in the century, 00-99 | `%Y` | year |
| `%z` | offset from UTC, `-0500` | `%Z` | zone abbreviation |
| `%%` | `%` | | |

The `E` and `O` modifiers (`%Ec`, `%Oy` and the rest) are taken and
ignored: the `"C"` locale has no alternative forms, and the library has
no other `LC_TIME`.  `%Y` has no padding, so year 436 is `436`.  `%z`
and `%Z` read `tm_gmtoff` and `tm_zone`, which `localtime` and `mktime`
fill in; for `gmtime`'s result they are `+0000` and `UTC`.

```{.c .run env="TZ=America/New_York"}
#include <stdio.h>
#include <time.h>

int main(void)
{
    time_t t = 1700000000;
    char buf[64];
    size_t n;

    printf("%s", asctime(gmtime(&t)));
    strftime(buf, sizeof buf, "%A %d %B %Y, %I:%M %p", gmtime(&t));
    printf("%s\n", buf);
    strftime(buf, sizeof buf, "%F %T %z %Z", localtime(&t));
    printf("%s\n", buf);
    strftime(buf, sizeof buf, "%j %U %W %V %G %u", gmtime(&t));
    printf("%s\n", buf);
    n = strftime(buf, 8, "%Y-%m-%d", gmtime(&t));
    printf("%zu\n", n);
    return 0;
}
```

```{.output}
Tue Nov 14 22:13:20 2023
Tuesday 14 November 2023, 10:13 PM
2023-11-14 17:13:20 -0500 EST
318 46 46 46 2023 2
0
```

## Signals

A signal is an event that interrupts the program: an error it made, or
a request from outside.  `<signal.h>` names the six C requires, with
Linux's numbers:

| Signal | Number | Meaning |
|---|---|---|
| `SIGABRT` | 6 | abnormal termination, as from `abort` |
| `SIGFPE` | 8 | an erroneous arithmetic operation |
| `SIGILL` | 4 | an invalid instruction |
| `SIGINT` | 2 | an interactive attention signal |
| `SIGSEGV` | 11 | an invalid access to storage |
| `SIGTERM` | 15 | a request to terminate |

The machine runs one program, and nothing outside it sends it a
signal.  Nor does the machine raise one for an error: division never
traps (an integer divided by zero is -1, its remainder the dividend),
and an access outside the program's memory stops the machine, with a
message on standard error and the status 139.  So a handler runs only
when the program raises its signal itself, by `raise` or `abort`.

`signal(sig, func)` sets what a signal does, and returns what it did
before:
- `SIG_DFL`, the default, ends the program with the status a shell
  reports for one a signal killed, 128 and the number.  What it had
  written is sent, but no `atexit` function runs.
- `SIG_IGN` ignores the signal.
- A function is a handler: `raise(sig)` calls it with the signal's
  number, and returns when it does.

A number that is not a signal gives `SIG_ERR` and `errno` `EINVAL`.

A handler stays installed after it runs, as glibc and the BSDs have
it, and while it runs its signal is blocked: a handler that raises its
own signal is not called inside itself, but again when it returns.  C
allows that choice or the other, the handler reset to `SIG_DFL`
(7.14.1.1p3).

A handler may do little by C's rules (7.14.1.1p5).  It may assign to an
object of type `volatile sig_atomic_t`, call `signal` for its own
signal, and call `abort`, `_Exit` and `quick_exit`; for a signal from
`raise` or `abort` it may not call `raise`.  `sig_atomic_t` is an
`int`, `SIG_ATOMIC_MIN` to `SIG_ATOMIC_MAX`.  Here, where every signal
comes from `raise`, a handler runs as an ordinary function, and calling
the library from it does no harm; but the program is then not portable.

`abort` raises `SIGABRT`.  A handler that returns does not save the
program: `abort` sets the default and raises it again, and the program
ends with the status 134 however `SIGABRT` was set.

```{.c .run status="143"}
#include <signal.h>
#include <stdio.h>

static volatile sig_atomic_t seen;

static void handler(int sig)
{
    seen = sig;
}

int main(void)
{
    void (*old)(int);

    old = signal(SIGINT, handler);
    printf("%d\n", old == SIG_DFL);
    printf("%d %d\n", raise(SIGINT), (int)seen);
    signal(SIGINT, SIG_IGN);
    seen = 0;
    printf("%d %d\n", raise(SIGINT), (int)seen);
    printf("%d\n", signal(99, handler) == SIG_ERR);
    printf("bye\n");
    raise(SIGTERM);
    printf("not printed\n");
    return 0;
}
```

```{.output}
1
0 2
0 0
1
bye
```

## Non-local jumps

`setjmp(env)` saves the place it was called from in a `jmp_buf`, and
returns 0.  `longjmp(env, val)` goes back there, from however deep in
calls since, and `setjmp` returns again, with `val`, or 1 if `val` is
0.  The functions between are left without returning.

A `jmp_buf` is an array of 21 `int`s: the registers a function keeps
for its caller, r11 to r28, then the stack pointer, the frame pointer
and the return address.  Both libraries assemble the one
`runtime/setjmp.s`.

C allows `setjmp` in four places only (7.13.1.1p4), each the whole
controlling expression of an `if`, `switch`, `while`, `do` or `for`,
or an expression statement:
- `setjmp(env)` alone, or with `!` before it;
- compared to an integer constant expression, as `setjmp(env) == 0`;
- the whole of an expression statement, perhaps cast to `void`.

The function that called `setjmp` must not have returned when
`longjmp` jumps: the place is gone.  After the jump, its local
variables hold what they held at the `longjmp`, except those it
changed after `setjmp` that are not `volatile`, whose values are
indeterminate (7.13.2.1p3): they may be in registers that `setjmp`
saved.

A handler may leave by `longjmp`, unless it is for a signal raised
within one; its signal is then unblocked, as if it had returned.

```{.c .run}
#include <setjmp.h>
#include <signal.h>
#include <stdio.h>

static jmp_buf env;

static void dive(int depth, int code)
{
    if (depth > 0)
        dive(depth - 1, code);
    else
        longjmp(env, code);
}

static void handler(int sig)
{
    longjmp(env, 100 + sig);
}

int main(void)
{
    volatile int tries = 0;
    int r;

    switch (setjmp(env)) {
    case 0:
        dive(10, 0);
        break;
    case 1:
        printf("longjmp with 0 returns 1\n");
        break;
    }
    r = setjmp(env);
    tries++;
    if (r < 3)
        dive(r * 5, r + 1);
    printf("%d %d\n", r, tries);
    signal(SIGTERM, handler);
    if (setjmp(env) == 0)
        raise(SIGTERM);
    if (setjmp(env) == 0)
        raise(SIGTERM);
    printf("out of the handler twice\n");
    return 0;
}
```

```{.output}
longjmp with 0 returns 1
3 4
out of the handler twice
```

`tries` is `volatile` because it changes after `setjmp` and is read
after `longjmp`.
