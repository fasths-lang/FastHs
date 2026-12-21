/* Standalone reduced controls, for the nonnegative ranges in PLAN.md. */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>

int main(int argc, char **argv) {
    uint64_t n, s = 0;
    if (argc != 2 || scanf("%" SCNu64, &n) != 1) return 1;
    if (!strcmp(argv[1], "fib")) {
        uint64_t t = 1;
        for (int i = 63; i >= 0; --i) {
            uint64_t a = s*(2*t-s), b = s*s+t*t;
            if ((n >> i) & 1) { s=b; t=a+b; }
            else { s=a; t=b; }
        }
    } else if (!strcmp(argv[1], "loop")) {
        uint64_t g = n/7;
        s = g*91 + 147*g*(g-1)/2;
        for (uint64_t i = 1; i <= n%7; ++i) s += i*(7*g+i);
    } else if (!strcmp(argv[1], "lists")) {
        for (uint64_t i = 0; i < 40 && i < n; ++i) {
            uint64_t k = (n-i)/2;
            s += 3*k*(k+1);
        }
    } else return 2;
    printf("%" PRIu64 "\n", s);
    return 0;
}
