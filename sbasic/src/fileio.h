#ifndef SBASIC_FILEIO_H
#define SBASIC_FILEIO_H

#include "value.h"
#include <stdio.h>

/* File numbers are 1 to 255 (QBasic); how many are open at once is the
 * host's affair. */
#define MAX_FILE_HANDLES 255
#define FILE_ALL (-100000)              /* CLOSE alone: no number a program can give */

typedef enum {
    FMODE_NONE,
    FMODE_INPUT,
    FMODE_OUTPUT,
    FMODE_APPEND,
    FMODE_BINARY,
    FMODE_RANDOM,
} file_mode_t;

/* OPEN's ACCESS, beside the mode: mode | FACC_READ, ... (neither: both) */
#define FACC_READ 16
#define FACC_WRITE 32

typedef struct file_handle file_handle_t;

void fileio_close_all(void);

/* OPEN name FOR mode [ACCESS ...] AS #handle LEN = reclen */
error_t fileio_open(const sb_string_t *name, int mode, int handle, int reclen);
/* OPEN's mode given as a string, "I", "O", "A", "R" or "B" */
error_t fileio_mode(const value_t *v, int *mode);
error_t fileio_close(int handle);

/* the open file #handle, for reading or for writing as text (INPUT #,
 * LINE INPUT #; PRINT #, WRITE #), or any */
error_t fileio_get(int handle, file_handle_t **f);
error_t fileio_reader(int handle, file_handle_t **f);
error_t fileio_writer(int handle, file_handle_t **f);

/* text from it: its next character, -1 at the end, which fileio_end makes
 * the error it is; and one character put back */
int fileio_getc(file_handle_t *f);
void fileio_ungetc(int c, file_handle_t *f);
error_t fileio_end(const file_handle_t *f);
/* INPUT$(n, #f): n bytes as they are (*got of them: a BINARY file's may be
 * fewer, which EOF then tells) */
error_t fileio_input(file_handle_t *f, char *buf, int n, int *got);

/* text to it: the bytes, a newline its end of line.  What went wrong is
 * kept for fileio_error, which forgets it */
void fileio_write(file_handle_t *f, const char *s, int len);
void fileio_write_end(file_handle_t *f);        /* WRITE #'s end of line */
error_t fileio_error(void);
int *fileio_col(file_handle_t *f);
int fileio_width(file_handle_t *f);             /* WIDTH #n's, or 0 */
error_t fileio_set_width(int handle, int w);
/* where its text goes: a file (or nowhere), the screen or the printer */
enum { FDEV_FILE, FDEV_NULL, FDEV_SCREEN, FDEV_PRINTER, FDEV_KEYBOARD };
int fileio_device(const file_handle_t *f);

/* GET and PUT: the file, BINARY or RANDOM; the place given, a byte or a
 * record from 1; then n bytes as one item or record (those past the end
 * 0, *got how many there were), or a RANDOM file's record buffer */
error_t fileio_getput(int handle, file_handle_t **f);
error_t fileio_seek(int handle, int pos);
error_t fileio_get_bytes(file_handle_t *f, void *buf, int n, int *got);
error_t fileio_put_bytes(file_handle_t *f, const void *buf, int n);
error_t fileio_get_buffer(int handle);
error_t fileio_put_buffer(int handle);
int fileio_reclen(const file_handle_t *f);      /* a RANDOM file's, else 0 */
void fileio_set_eof(file_handle_t *f, int past);

/* FIELD #handle, width AS v$, ...: begun, then each width's string, which
 * is the buffer's bytes (value.h: string_is_field) -- NULL when the
 * statement has already failed.  fileio_field_set changes one's bytes in
 * the buffer, and every string that shares them */
error_t fileio_field_begin(int handle);
error_t fileio_field_item(int width, sb_string_t **s);
void fileio_field_set(sb_string_t *s, const char *data);

/* EOF, LOC, SEEK, LOF and FILEATTR, FREEFILE */
error_t fileio_eof(int handle, int *out);
error_t fileio_loc(int handle, int *out);
error_t fileio_pos(int handle, int *out);
error_t fileio_lof(int handle, int *out);
error_t fileio_attr(int handle, int what, int *out);
int fileio_freefile(void);

/* LOCK and UNLOCK (one program has the files: only what is checked) */
error_t fileio_lock(int handle, int has, int from, int to);

/* KILL (a pattern too), NAME, MKDIR, RMDIR and CHDIR */
error_t fileio_kill(const sb_string_t *name);
error_t fileio_rename(const sb_string_t *from, const sb_string_t *to);
error_t fileio_mkdir(const sb_string_t *name);
error_t fileio_rmdir(const sb_string_t *name);
error_t fileio_chdir(const sb_string_t *name);

/* a name as the host has it: DOS's backslashes made slashes, the spaces
 * at its end and a drive's letter (C:) gone; the caller's to free */
char *fileio_path(const char *name, int len);
/* whether name matches a pattern of * and ?, any case; *.* is every name */
int fileio_match(const char *pattern, const char *name);
/* the names that match spec (a directory: all in it), sorted, as a list
 * ended by NULL, a directory's with a / after it; the caller's to free,
 * names and list */
error_t fileio_names(const char *spec, char ***names);
void fileio_names_free(char **names);

#endif
