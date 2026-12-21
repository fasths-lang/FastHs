#include <stdio.h>
#include <inttypes.h>

int main(void) {
    int64_t n;
    if (scanf("%" SCNd64, &n) != 1) return 1;
    uint64_t total = 0;
    for (int k = 0; k < 40; ++k) {
        uint64_t part = 0;
        for (int64_t i = n-k; i > 0; --i) {
            int64_t x = i*3;
            if (x % 2 == 0) part += x;
        }
        total += part;
    }
    printf("%" PRIu64 "\n", total);
}
