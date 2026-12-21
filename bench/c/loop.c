#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>

int main(void) {
    int64_t n = 0;
    if (scanf("%" SCNd64, &n) != 1) return 1;
    uint64_t acc = 0;
    for (int64_t i = n; i > 0; i--) {
        acc += (uint64_t)((i % 7) * i);
    }
    printf("%" PRId64 "\n", (int64_t)acc);
    return 0;
}
