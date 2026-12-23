/* fmemopen: the null byte after what was written, end of file on a short read, ungetc before fread and with fseek and ftell */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
int main(void){ char b[40], w[60]; FILE *f; int r; long t;
 memset(b,'#',39); b[39]=0; f=fmemopen(b,40,"w"); fprintf(f,"hello"); fclose(f); printf("[%s]\n",b);
 memset(b,'#',39); f=fmemopen(b,40,"w"); fprintf(f,"hello"); fflush(f); printf("[%s]\n",b); fclose(f);
 strcpy(b,"0123456789"); f=fmemopen(b,10,"r"); r=fread(w,1,50,f); printf("%d eof %d\n",r,feof(f)!=0); fclose(f);
 f=fmemopen(b,10,"r"); r=fgetc(f); ungetc('Q',f); r=fread(w,1,3,f); w[r]=0; printf("%s\n",w); t=ftell(f); printf("%ld\n",t); fclose(f);
 f=fmemopen(b,10,"r"); fgetc(f); ungetc('Q',f); fseek(f,5,SEEK_SET); printf("%c\n",fgetc(f)); ungetc('R',f); printf("%ld\n",ftell(f)); fclose(f);
 f=fmemopen(b,10,"r"); fgetc(f); r=fseek(f,-4,SEEK_SET); printf("%d %d",r,ferror(f)!=0); printf(" %c\n",fgetc(f));
 while(fgetc(f)!=EOF); r=fgetc(f); printf("%d %d\n",r,feof(f)!=0); fclose(f);
 return 0;}
