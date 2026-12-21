#ifndef FASTHS_VISIT_H
#define FASTHS_VISIT_H
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif
/* Synchronous. The caller owns all memory. Status 0 continues, any other
   status stops the traversal. -1 also denotes invalid arguments. */
typedef int64_t (*fhs_visitor)(int64_t value, void *context);
int64_t fhs_visit64(const int64_t *input, int64_t count, fhs_visitor callback, void *context);
#ifdef __cplusplus
}
#endif
#endif
