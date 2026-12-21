/* Keep all 40 traversals, as in bench/fasths/lists.hs. */
#include <stdio.h>
#include <stdint.h>
#include <inttypes.h>
int main(void) {
    int64_t n;
    if (scanf("%" SCNd64, &n) != 1) return 1;
    volatile int64_t round_n = n;
    uint64_t sum = 0;
    for (int k=0; k<40; k++) {
        uint64_t part = 0;
        for (int64_t i=round_n; i>0; i--) {
            uint64_t x = (uint64_t)i * 3;
            if (x % 2 == 0) part += x;
        }
        sum += part;
    }
    printf("%" PRIu64 "\n",sum);
    return 0;
}
