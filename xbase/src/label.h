#ifndef LABEL_H
#define LABEL_H

#include <stdio.h>
#include "dbf.h"
#include "expr.h"

#define LBL_FILE_SIZE       1034
#define LBL_MAX_LINES       16
#define LBL_EXPR_SIZE       60

typedef struct {
    char remark[61];        /* Description */
    int height;             /* Lines per label */
    int width;              /* Characters per label */
    int left_margin;        /* Left margin */
    int lines_between;      /* Blank lines between label rows */
    int spaces_between;     /* Spaces between labels across */
    int across;             /* Labels per row (1-N) */
    int num_lines;          /* Actual content lines (= height) */
    char lines[LBL_MAX_LINES][LBL_EXPR_SIZE + 1];  /* Content expressions */
} lbl_def_t;

/* Initialize with defaults */
void lbl_init(lbl_def_t *def);

/* Read/write binary .LBL file (return 0=ok, -1=error) */
int lbl_read(const char *filename, lbl_def_t *def);
int lbl_write(const char *filename, const lbl_def_t *def);

#define LBL_BAND            2048
#define LBL_CELL            300

/* A run of LABEL FORM, in the layout report_clipper_layout() says:
 * label_begin, label_record for each record of the command's walk (the
 * record current), label_end (the last band; it frees the run).
 * label_sample is SAMPLE's band of asterisks (dBASE).  fp is TO FILE's
 * file or TO PRINT's spool, NULL for neither; console, the screen too */
typedef struct label_run label_run_t;
label_run_t *label_begin(lbl_def_t *def, expr_ctx_t *ectx, FILE *fp, int console);
void label_sample(label_run_t *r);
int label_dbase(const label_run_t *r);
void label_record(label_run_t *r);
void label_end(label_run_t *r);

#endif
