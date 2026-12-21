#define _POSIX_C_SOURCE 200809L
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(int argc, char **argv) {
    if (argc != 2) return 1;
    FILE *in = fopen(argv[1], "r");
    if (!in) return 2;
    int64_t total = 0;
#ifdef _WIN32
    /* The benchmark writes ASCII lines. Accumulate long lines across
       chunks as the Windows CRT has no POSIX getline. */
    char buf[4096];
    size_t len = 0;
    unsigned char last = 0;
    while (fgets(buf, sizeof buf, in)) {
        size_t n = strlen(buf);
        int end = n && buf[n-1] == '\n';
        if (end) --n;
        if (n) last = (unsigned char)buf[n-1];
        len += n;
        if (end && len) {
            total += len + last;
            len = 0;
        }
    }
    if (len) total += len + last;
#else
    char *s = NULL;
    size_t cap = 0;
    for (;;) {
        ssize_t n = getline(&s, &cap, in);
        if (n < 0) break;
        if (n && s[n-1] == '\n') n--;
        if (n) total += n + (unsigned char)s[n-1];
    }
    free(s);
#endif
    int err = ferror(in);
    fclose(in);
    printf("%" PRId64 "\n", total);
    return err != 0;
}
