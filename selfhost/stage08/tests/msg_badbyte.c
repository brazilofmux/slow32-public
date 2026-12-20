/* A byte that is no UTF-8 character, in a narrow literal: kept, and
 * warned of, as clang does (C manual appendix B). */
char s[] = "café";
int c = 'é';
int main(void) { return s[3] == c ? 0 : 1; }
