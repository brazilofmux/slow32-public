#include "terminal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <term.h>
#include <termios.h>

static int term_state = 0; /* 0=uninitialized, 1=available, -1=unavailable */
static int cur_fg = 7;
static int cur_bg = 0;
static int term_debug = -1;
static int warned_no_term_for_inkey = 0;
static int scrolling;           /* a scrolling region is set */

static int debug_enabled(void) {
    if (term_debug >= 0)
        return term_debug;
    const char *v = getenv("SBASIC_TERM_DEBUG");
    if (!v || !v[0] || strcmp(v, "0") == 0)
        term_debug = 0;
    else
        term_debug = 1;
    return term_debug;
}

/* The terminal service draws at once; PRINT's text waits in stdout's
 * buffer.  What PRINT wrote must go first, or text printed before a
 * LOCATE, CLS or COLOR comes out after it (PRINT "ab"; : LOCATE 3, 10
 * showed the move, then "ab"). */
static void term_sync(void) {
    fflush(stdout);
}

static void ensure_init(void) {
    if (term_state != 0)
        return;
    int rc = term_init();
    term_state = (rc == 0) ? 1 : -1;
    if (debug_enabled()) {
        if (term_state == 1) {
            fprintf(stderr, "SBASIC TERM DEBUG: term service enabled\n");
        } else {
            fprintf(stderr, "SBASIC TERM DEBUG: term service unavailable; using ANSI fallback\n");
        }
    }
}

int sb_term_init(void) {
    ensure_init();
    return (term_state == 1) ? 0 : -1;
}

void sb_term_shutdown(void) {
    if (scrolling) { fputs("\033[r", stdout); scrolling = 0; fflush(stdout); }
    sb_term_lines();
    if (term_state == 1) {
        term_sync();
        term_cleanup();
    }
    term_state = 0;
}

/* (a foreground past 15: that less 16, blinking on a PC, steady here) */
static int clamp_ansi_color(int c) { return c < 0 ? 0 : c > 31 ? 31 : c; }

void sb_term_cls(void) {
    ensure_init();
    if (term_state == 1) {
        term_sync();
        term_clear(0);
        term_gotoxy(1, 1);
        return;
    }
    fputs("\033[2J\033[H", stdout);
    fflush(stdout);
}

void sb_term_clear_rows(int top, int bottom) {
    for (int r = top; r <= bottom; r++) {
        sb_term_locate(r, 1);
        if (term_state == 1) term_clear(1);
        else fputs("\033[K", stdout);
    }
}

/* VIEW PRINT's rows as the terminal's scrolling region (top 0: all), and
 * the cursor */
void sb_term_scroll(int top, int bottom, int row, int col) {
    if (top) printf("\033[%d;%dr", top, bottom);
    else fputs("\033[r", stdout);
    scrolling = top != 0;
    sb_term_locate(row, col);
}

/* n cells of a row, each in its colors, then the colors in force */
void sb_term_row(int row, const unsigned char *ch, const unsigned char *at, int n) {
    int fg = cur_fg, bg = cur_bg, a = -1;
    sb_term_locate(row, 1);
    for (int i = 0; i < n; i++) {
        if (at[i] != a) {
            a = at[i];
            sb_term_color(a & 15, a >> 4 & 7, 1, 1);
        }
        putchar(ch[i] < 32 ? ' ' : ch[i]);
    }
    sb_term_color(fg, bg, 1, 1);
}

void sb_term_locate(int row, int col) {
    ensure_init();
    if (row < 1) row = 1;
    if (col < 1) col = 1;
    if (term_state == 1) {
        term_sync();
        term_gotoxy(row, col);
        return;
    }
    printf("\033[%d;%dH", row, col);
    fflush(stdout);
}

int sb_term_attr(void) { return (cur_fg & 15) | (cur_bg & 7) << 4 | (cur_fg & 16) << 3; }

void sb_term_putat(int row, int col, int ch, int attr, int crow, int ccol) {
    int fg = attr & 15, bg = attr >> 4 & 7;
    ensure_init();
    if (term_state == 1) {
        term_sync();
        term_gotoxy(row, col);
        term_set_attr(fg >= 8 ? 1 : 0);
        term_set_color(fg & 7, bg);
        putchar(ch);
        term_sync();
        term_set_attr(cur_fg & 8 ? 1 : 0);
        term_set_color(cur_fg & 7, cur_bg & 7);
        term_gotoxy(crow, ccol);
        return;
    }
    printf("\0337\033[%d;%dH\033[%d;%dm%c\0338", row, col,
           fg < 8 ? 30 + fg : 90 + fg - 8, 40 + bg, ch);
    fflush(stdout);
}

void sb_term_color(int fg, int bg, int has_fg, int has_bg) {
    ensure_init();

    if (!has_fg && !has_bg) {
        cur_fg = 7;
        cur_bg = 0;
    } else {
        if (has_fg) cur_fg = clamp_ansi_color(fg);
        if (has_bg) cur_bg = clamp_ansi_color(bg);
    }

    int fgc = cur_fg & 15;
    if (term_state == 1) {
        int service_fg = fgc & 7;
        term_sync();
        int service_bg = cur_bg & 7;
        term_set_attr((fgc >= 8) ? 1 : 0);
        term_set_color(service_fg, service_bg);
        return;
    }

    if (!has_fg && !has_bg) {
        fputs("\033[0m", stdout);
        fflush(stdout);
        return;
    }

    if (fgc < 8) {
        printf("\033[%d", 30 + fgc);
    } else {
        printf("\033[%d", 90 + (fgc - 8));
    }
    if (cur_bg < 8) {
        printf(";%dm", 40 + cur_bg);
    } else {
        printf(";%dm", 100 + (cur_bg - 8));
    }
    fflush(stdout);
}

/* Keys as they are struck and not shown, from the first one asked for until
 * a line is read (sb_term_lines).  Not term_set_raw about each look: that
 * drops what was typed and not yet read; and only these two modes, for ^C
 * is still to stop a program that waits for a key. */
static struct termios keys_was;
static int keys_raw;

static void keys_on(void) {
    struct termios t;
    if (keys_raw || tcgetattr(0, &t) != 0) return;
    keys_was = t;
    t.c_lflag &= ~(tcflag_t)(ICANON | ECHO);
    keys_raw = tcsetattr(0, TCSANOW, &t) == 0;
}

void sb_term_lines(void) {
    if (!keys_raw) return;
    tcsetattr(0, TCSANOW, &keys_was);
    keys_raw = 0;
}

/* a line read with the cursor to stay after it: back from the Enter that
 * the terminal showed, to col */
void sb_term_stay(int col) { printf("\033[A\033[%dG", col); }

int sb_term_inkey(char out[2]) {
    ensure_init();
    if (term_state != 1) {
        if (debug_enabled() && !warned_no_term_for_inkey) {
            fprintf(stderr, "SBASIC TERM DEBUG: INKEY$ disabled (no term service)\n");
            warned_no_term_for_inkey = 1;
        }
        return 0;
    }

    keys_on();
    if (!term_kbhit()) return 0;
    int ch = term_getkey();
    if (ch < 0)
        return 0;
    out[0] = (char)(ch & 0xFF);
    out[1] = '\0';
    return 1;
}

/* a key waited for: 0 when there is no terminal to ask, or it is gone */
int sb_term_wait(void) {
    ensure_init();
    if (term_state != 1) return 0;
    keys_on();
    return term_wait_key(-1) > 0;
}
