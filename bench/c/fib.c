#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>

static int64_t fib(int64_t n) {
    if (n == 0) return 0;
    if (n == 1) return 1;
    return fib(n - 1) + fib(n - 2);
}

int main(void) {
    int64_t n = 0;
    if (scanf("%" SCNd64, &n) != 1) return 1;
    printf("%" PRId64 "\n", fib(n));
    return 0;
}
