#include <stdint.h>
#include <string.h>
#include <unistd.h>

int64_t fhs_job(const void *src, int64_t n, void *dst, int64_t cap) {
    if (n == 0)
        return -11;
    if (n > cap)
        return -90;
    memcpy(dst, src, n);
    return n;
}
int64_t fhs_pause(void) { return usleep(1000); }
