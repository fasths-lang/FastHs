#include "visit.h"
#include <assert.h>
#include <stddef.h>
#include <string.h>

static int64_t record(int64_t v, void *context) {
    const int64_t expected[] = {INT64_MIN + 1, -20, 1, INT64_MAX - 1};
    int *pos = (int *)context;
    assert(*pos < 4 && v == expected[*pos]);
    return ++*pos == 3 ? INT64_MIN : 0;
}

int main(void) {
    int64_t values[] = {INT64_MIN, -7, 0, INT64_MAX};
    int64_t before[4];
    memcpy(before, values, sizeof values);
    int n = 0;
    assert(fhs_visit64(NULL, 0, record, &n) == 0);
    assert(fhs_visit64(NULL, 1, record, &n) == -1);
    assert(fhs_visit64(values, INT64_MAX, record, &n) == -1);
    assert(fhs_visit64(values, -1, record, &n) == -1);
    assert(fhs_visit64(values, 4, NULL, &n) == -1 && n == 0);
    assert(fhs_visit64(values, 4, record, &n) == INT64_MIN && n == 3);
    assert(!memcmp(values, before, sizeof values));
    return 0;
}
