/* HOSTLEG -- a seek that fails leaves the stream where it was and sets no
 * error; setvbuf keeps the order of what was written; remove takes an empty
 * directory; %f of scanf rounds once. */
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
static void where(const char *what, int r, FILE *fp) {
    long at = ftell(fp);
    printf("%s: %d error %d eof %d at %ld", what, r != 0, ferror(fp) != 0, feof(fp) != 0, at);
    printf(" next %c\n", fgetc(fp));
}
int main(void) {
    FILE *fp = fopen("seekfail.tmp", "w");
    char w[80];
    float f = 0;
    double d = 0;
    int i, r;
    for (i = 0; i < 9000; i++) fputc('a' + i % 26, fp);
    fclose(fp);
    fp = fopen("seekfail.tmp", "r");
    for (i = 0; i < 5; i++) fgetc(fp);
    r = fseek(fp, -10, SEEK_SET); where("before the start", r, fp);
    r = fseek(fp, -1000, SEEK_CUR); where("back too far", r, fp);
    r = fseek(fp, 0, 77); where("no such whence", r, fp);
    r = fseek(fp, -9001, SEEK_END); where("before the start from the end", r, fp);
    r = fseek(fp, -2, SEEK_CUR); where("back two", r, fp);
    r = (int)fread(w, 1, 26, fp); w[r] = 0; printf("%s\n", w);
    fclose(fp);

    fp = fopen("seekfail.tmp", "r+");
    fgets(w, 4, fp); fseek(fp, -999, SEEK_SET); fseek(fp, 0, SEEK_CUR); fputs("XYZ", fp);
    rewind(fp); fgets(w, 12, fp); puts(w);
    fclose(fp);

    fp = fopen("seekfail.tmp", "w");
    fputs("one ", fp); setvbuf(fp, NULL, _IONBF, 0); fputs("two ", fp); setvbuf(fp, NULL, _IOFBF, 512); fputs("three", fp);
    fclose(fp);
    fp = fopen("seekfail.tmp", "r"); fgets(w, 50, fp); puts(w); fclose(fp);

    r = mkdir("seekfail.dir", 0777); printf("mkdir %d", r);
    r = remove("seekfail.dir"); printf(" remove %d", r);
    r = remove("seekfail.dir"); printf(" again %d\n", r);
    r = remove("seekfail.tmp"); printf("remove %d\n", r);

    r = sscanf("1.00000005960464477539062501", "%f", &f); printf("%d %a\n", r, f);
    r = sscanf("7.0064923216240854e-46 1.00000005960464477539062501", "%f%lf", &f, &d); printf("%d %a %a\n", r, f, d);
    return 0;
}
