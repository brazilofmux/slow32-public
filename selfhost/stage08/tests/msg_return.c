/* the warning names the return's line (7), not the next token's (9) */
char *g;
char *pick(const char *s, int which)
{
    g = 0;
    if (which)
        return s;

    return 0;
}
