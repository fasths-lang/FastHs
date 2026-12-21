#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <sys/socket.h>
#include <time.h>
#include <vector>

static int64_t nanos() {
    timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now)) abort();
    return int64_t(now.tv_sec) * 1000000000 + now.tv_nsec;
}

int main(int argc, char** argv) {
    const int count = argc - 2, iterations = atoi(argv[1]);
    if (count < 1 || iterations < 1) return 1;
    std::vector<int> sockets;
    for (int i = 2; i < argc; ++i) sockets.push_back(atoi(argv[i]));
    std::vector<int64_t> start(count), latencies;
    latencies.reserve(count * iterations);
    auto begin = nanos();
    for (int round = -256; round < iterations; ++round) {
        if (!round) begin = nanos();
        for (int k = 0; k < count; ++k) {
            uint8_t value = (round + k) & 255;
            start[k] = nanos();
            if (send(sockets[k], &value, 1, MSG_NOSIGNAL) != 1) return 2;
        }
        for (int k = 0; k < count; ++k) {
            uint8_t value = 0;
            if (recv(sockets[k], &value, 1, MSG_WAITALL) != 1 ||
                value != ((round + k) & 255)) return 3;
            if (round >= 0) latencies.push_back(nanos() - start[k]);
        }
    }
    const double seconds = (nanos() - begin) * 1e-9;
    std::sort(latencies.begin(), latencies.end());
    const size_t n = latencies.size();
    printf("{\"responses\":%zu,\"rps\":%.1f,\"p50_us\":%.3f,\"p99_us\":%.3f,"
           "\"max_us\":%.3f}\n", n, n/seconds, latencies[(n-1)/2]/1e3,
           latencies[(99*n-1)/100]/1e3, latencies.back()/1e3);
}
