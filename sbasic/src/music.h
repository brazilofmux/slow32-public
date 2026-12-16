#ifndef SBASIC_MUSIC_H
#define SBASIC_MUSIC_H
#include "error.h"
/* PLAY s$, silently: Illegal function call for what a string may not say */
error_t music_play(const char *s, int len);
/* PLAY(n): the notes not yet begun */
int music_count(void);
/* SOUND f, seconds: waits until the SOUND before it has begun; 0 seconds
 * ends what is playing */
void music_sound(double seconds);
/* BEEP: waits for all of it to end */
void music_beep(void);
void music_reset(void);
#endif
