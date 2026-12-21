/* C control for the same packed inputs and 64-bit buffers as Kernels.hs. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    if (argc != 3) return 2;
    size_t job = strtoul(argv[1], NULL, 10), n = strtoul(argv[2], NULL, 10);
    if (n == 0 || n > 32000000 || (job != 2 && job != 3)) return 2;
    uint64_t sum = 0;
    if (job == 2) {
        uint64_t *a = calloc(n + 1, sizeof *a);
        if (!a) return 1;
        for (size_t i = 2; i <= n; ++i) {
            if (a[i]) continue;
            ++sum;
            for (size_t j = i*i; j <= n; j += i) a[j] = 1;
        }
        free(a);
    } else {
        uint64_t *a = malloc(n * sizeof *a), *b = malloc(n * sizeof *b);
        if (!a || !b) { free(a); free(b); return 1; }
        for (size_t i = 0; i < n; ++i) a[i] = (7919*i+73) % 65521;
        for (size_t i = 0; i < n; ++i) b[i] = (24593*i+53) % 131071;
        for (size_t i = 0; i < n; ++i) sum += a[i]*b[i];
        free(a);
        free(b);
    }
    printf("%" PRIu64 "\n", sum);
    return 0;
}
