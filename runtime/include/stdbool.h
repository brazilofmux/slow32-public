// runtime/include/stdbool.h (SLOW-32)
#ifndef _SLOW32_STDBOOL_H_
#define _SLOW32_STDBOOL_H_

// bool, true and false are C++'s own words
#ifndef __cplusplus
#define bool _Bool
#define true 1
#define false 0
#endif
#define __bool_true_false_are_defined 1

#endif
