#ifndef SET_H
#define SET_H

#include <stdio.h>

typedef enum {
    DATE_AMERICAN,   /* MM/DD/YY */
    DATE_ANSI,       /* YY.MM.DD */
    DATE_BRITISH,    /* DD/MM/YY */
    DATE_FRENCH,     /* DD/MM/YY */
    DATE_GERMAN,     /* DD.MM.YY */
    DATE_ITALIAN,    /* DD-MM-YY */
    DATE_JAPAN,      /* YY/MM/DD */
    DATE_USA,        /* MM-DD-YY (Clipper) */
    DATE_CUSTOM      /* SET DATE FORMAT's picture (date.c) */
} date_format_t;

typedef struct set_options {
    int talk;
    int deleted;
    int exact;
    int heading;
    int confirm;
    int bell;
    int safety;
    int console;
    int decimals;
    int fixed;        /* SET FIXED: every number shown with SET DECIMALS places */
    int cursor;
    int scoreboard;     /* SET SCOREBOARD: Clipper's reader shows Ins at row 0 when on */       /* SET CURSOR ON/OFF, SETCURSOR(): 0 none, 1 normal (Clipper's shapes) */
    date_format_t date_format;
    int device;       /* 0 = SCREEN, 1 = PRINT */
    int century;      /* 0=OFF (2-digit year), 1=ON (4-digit year) */
    int date_format_upper;   /* SET CENTURY switched since the format was set:
                                Clipper's SET(_SET_DATEFORMAT) then reads
                                "MM/DD/YYYY", not "mm/dd/yyyy" (clipfn.c) */
    int escape;       /* 1=ON (Esc interrupts programs) */
    int echo;         /* 1=ON (echo lines during DO) */
    int margin;       /* left margin for printer output (0-254) */
    int message_row;  /* row for PROMPT MESSAGE display (-1=disabled) */
    int wrap;         /* 1=ON (MENU TO wraps around) */
    int menu;         /* SET MENU: EDIT's help box (dBASE III's default ON) */
    int status;       /* SET STATUS: EDIT, APPEND and INSERT's status bar (OFF, as CONFIG.DB has it) */
    int softseek;     /* 0=OFF, 1=ON (SEEK nearest on miss) */
    int unique;       /* 0=OFF, 1=ON (INDEX creates unique) */
    int memowidth;    /* display width for memo fields (default 50) */
    int epoch;        /* base year for 2-digit year window (0=default <50 rule) */
    char mark;        /* date separator override; '\0' = use format default */
    FILE *alternate_fp;   /* file for SET ALTERNATE TO (NULL if none) */
    int alternate_on;     /* 1 = actively logging */
    FILE *printer_fp;     /* SET PRINTER TO's file (NULL: the console stands in) */
    int printer_on;       /* SET PRINTER ON: the console stream goes to it too */
    int typeahead;        /* SET TYPEAHEAD TO n: kept (the keyboard buffer has one size here) */
    char path[256];       /* SET PATH TO directories (semicolon-separated) */
    char default_dir[256];  /* SET DEFAULT TO: kept, not yet used in file searches */
    char delimiters[8];     /* SET DELIMITERS TO: kept */
    char format[256];       /* SET FORMAT TO: kept */
    int delimiters_on, exclusive;   /* SET DELIMITERS / EXCLUSIVE ON|OFF: kept */
    int carry;            /* SET CARRY: APPEND and INSERT start from the record before */
    int intensity, help;  /* kept */
    int debug, step, dohistory, history, title;   /* dBASE III's, accepted: nothing here */
    char message_text[80];  /* dBASE III's SET MESSAGE TO "text" (kept; no status line) */
    char fkey[10][80];      /* SET FUNCTION n TO: what F1..F10 type */
} set_options_t;

void set_init(set_options_t *opts);
void set_execute(set_options_t *opts, const char *arg);
void set_display(const set_options_t *opts);
/* SET DATE FORMAT [TO] picture (Clipper 5.2) */
void set_fields_clear(void);   /* SET FIELDS's list emptied (CLEAR FIELDS) */
void set_date_picture(set_options_t *opts, const char *pict);
/* SET HEADING: as set, else the dialect's own (dBASE III on, Clipper off) */
int set_heading_on(const set_options_t *opts);

/* SET CODEPAGE: switch the program's codepage (codepage.h) */
void set_codepage(int cp);

#endif
