/* #pragma pack's warnings, clang's (selfhost ISSUES-147) */
#pragma pack(3)
#pragma pack(pop)
#pragma pack push
#pragma pack(bogus)
#pragma pack(push, 2)
#pragma pack(show)
#include "msg_pragma_pack.h"
int x;
int main(void) { return x; }
