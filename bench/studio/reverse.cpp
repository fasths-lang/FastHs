#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>
#include <vector>
#ifdef __GLIBC__
#include <malloc.h>
#endif
#ifdef USE_CPPAD
#include <cppad/cppad.hpp>
#else
#include <adolc/adolc.h>
#endif
using Clock = std::chrono::steady_clock;
using std::vector;

template<class T> T rosenbrock(const vector<T>& x) {
    T y = 0.;
    for (size_t i = 0; i + 1 < x.size(); ++i) {
        T a = x[i + 1] - x[i] * x[i], b = 1. - x[i];
        y += 100. * (a * a) + b * b;
    }
    return y;
}

static long long read_vm_hwm_kib() {
    std::ifstream in("/proc/self/status");
    std::string line;
    while (std::getline(in, line)) {
        if (line.rfind("VmHWM:", 0) == 0) {
            long long val = -1;
            if (std::sscanf(line.c_str() + 6, "%lld", &val) == 1) return val;
        }
    }
    return -1;
}

static size_t read_heap_bytes() {
#ifdef __GLIBC__
    struct mallinfo2 mi = mallinfo2();
    return mi.uordblks;
#else
    return 0;
#endif
}

static vector<double> lcg_dyadic(int64_t seed, size_t count, double denom) {
    int64_t state = seed & 0x7fffffffLL;
    vector<double> out(count);
    for (size_t i = 0; i < count; ++i) {
        state = (1103515245LL * state + 12345LL) & 0x7fffffffLL;
        int64_t v = ((state >> 16) & 255LL) - 128LL;
        out[i] = static_cast<double>(v) / denom;
    }
    return out;
}

static bool parse_dims(const char* s, vector<int>& dims) {
    dims.clear();
    const char* p = s;
    while (*p) {
        char* end = nullptr;
        long v = std::strtol(p, &end, 10);
        if (end == p || v <= 0) return false;
        dims.push_back(static_cast<int>(v));
        if (*end == 'x') p = end + 1;
        else if (*end == '\0') break;
        else return false;
    }
    return !dims.empty();
}

static double consume_vec(const vector<double>& v) {
    double s = 0.0;
    for (double x : v) s += x;
    return s;
}

static int run_baseline() {
    std::printf("mode baseline\n");
    std::printf("vm_hwm_kib %lld\n", read_vm_hwm_kib());
    std::printf("metric glibc_heap_bytes %zu\n", read_heap_bytes());
    std::printf("END\n");
    return 0;
}

#ifdef USE_CPPAD
static int run_ad_cppad(const std::string& workload, const char* size_str,
                        const std::string& variant, int warmup, int iters, int basis_idx) {
    if (variant != "cppad" || warmup < 0 || iters < 1) return 2;
    vector<int> dims;
    if (!parse_dims(size_str, dims)) return 2;

    using AD = CppAD::AD<double>;
    volatile double guard_sink = 0.0;
    long long cold_setup_ns = 0, trace_compile_ns = 0, first_exec_ns = 0, warmed_total_ns = 0;
    double sink = 0.0;
    vector<double> final_outputs;
    size_t tape_bytes = 0, size_op = 0, size_var = 0;

    if (workload == "rosenbrock_grad") {
        if (dims.size() != 1 || dims[0] < 2) return 2;
        int n = dims[0];
        auto t0 = Clock::now();
        vector<double> x(n), w1(1, 1.0);
        for (int i = 0; i < n; ++i) x[i] = (i * 17 % 127 - 63) / 64.0;
        auto t1 = Clock::now();
        cold_setup_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();

        auto t2 = Clock::now();
        vector<AD> ax(x.begin(), x.end());
        CppAD::Independent(ax);
        vector<AD> ay = {rosenbrock(ax)};
        CppAD::ADFun<double> f(ax, ay);
        f.optimize();
        auto t3 = Clock::now();
        trace_compile_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t3 - t2).count();

        vector<double> y(1), g(n);
        auto t4 = Clock::now();
        y = f.Forward(0, x);
        g = f.Reverse(1, w1);
        guard_sink = y[0] + consume_vec(g);
        auto t5 = Clock::now();
        first_exec_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t5 - t4).count());

        for (int k = 0; k < warmup; ++k) {
            y = f.Forward(0, x);
            g = f.Reverse(1, w1);
            guard_sink += y[0] + consume_vec(g);
        }

        auto t6 = Clock::now();
        for (int k = 0; k < iters; ++k) {
            y = f.Forward(0, x);
            g = f.Reverse(1, w1);
            sink += y[0] + consume_vec(g);
        }
        guard_sink = sink;
        auto t7 = Clock::now();
        warmed_total_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t7 - t6).count());

        tape_bytes = f.Memory();
        size_op = f.size_op();
        size_var = f.size_var();
        final_outputs.reserve(1 + n);
        final_outputs.push_back(y[0]);
        final_outputs.insert(final_outputs.end(), g.begin(), g.end());
    } else if (workload == "least_squares_grad") {
        if (dims.size() != 3) return 2;
        int m = dims[0], k = dims[1], p = dims[2];
        size_t n_a = (size_t)m * k, n_w = (size_t)k * p, n_b = (size_t)p, n_y = (size_t)m * p;
        size_t n_in = n_w + n_b, n_dyn = n_a + n_y;
        double inv_2mp = 1.0 / (2.0 * (double)m * (double)p);

        auto t0 = Clock::now();
        vector<double> raw = lcg_dyadic(20260029LL, n_a + n_w + n_b + n_y, 128.0);
        vector<double> dyn(n_dyn), wb(n_in), w1(1, 1.0);
        std::copy(raw.begin(), raw.begin() + n_a, dyn.begin());
        std::copy(raw.begin() + n_a, raw.begin() + n_a + n_in, wb.begin());
        std::copy(raw.begin() + n_a + n_in, raw.end(), dyn.begin() + n_a);
        auto t1 = Clock::now();
        cold_setup_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();

        auto t2 = Clock::now();
        vector<AD> ax(wb.begin(), wb.end());
        vector<AD> adyn(dyn.begin(), dyn.end());
        CppAD::Independent(ax, 0, false, adyn);
        AD sq_sum = 0.0;
        for (int i = 0; i < m; ++i) {
            for (int j = 0; j < p; ++j) {
                AD acc = 0.0;
                for (int t = 0; t < k; ++t) {
                    acc += adyn[(size_t)i * k + t] * ax[(size_t)t * p + j];
                }
                AD r = acc + ax[n_w + j] - adyn[n_a + (size_t)i * p + j];
                sq_sum += r * r;
            }
        }
        vector<AD> ay = {sq_sum * inv_2mp};
        CppAD::ADFun<double> f(ax, ay);
        f.optimize();
        auto t3 = Clock::now();
        trace_compile_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t3 - t2).count();

        vector<double> y(1), g(n_in);
        auto t4 = Clock::now();
        f.new_dynamic(dyn);
        y = f.Forward(0, wb);
        g = f.Reverse(1, w1);
        guard_sink = y[0] + consume_vec(g);
        auto t5 = Clock::now();
        first_exec_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t5 - t4).count());

        for (int r = 0; r < warmup; ++r) {
            f.new_dynamic(dyn);
            y = f.Forward(0, wb);
            g = f.Reverse(1, w1);
            guard_sink += y[0] + consume_vec(g);
        }

        auto t6 = Clock::now();
        for (int r = 0; r < iters; ++r) {
            f.new_dynamic(dyn);
            y = f.Forward(0, wb);
            g = f.Reverse(1, w1);
            sink += y[0] + consume_vec(g);
        }
        guard_sink = sink;
        auto t7 = Clock::now();
        warmed_total_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t7 - t6).count());

        tape_bytes = f.Memory();
        size_op = f.size_op();
        size_var = f.size_var();
        final_outputs.reserve(1 + n_in);
        final_outputs.push_back(y[0]);
        final_outputs.insert(final_outputs.end(), g.begin(), g.end());
    } else if (workload == "tensor_jvp" || workload == "tensor_vjp") {
        if (dims.size() != 3) return 2;
        int m = dims[0], k = dims[1], p = dims[2];
        size_t n_x = (size_t)m * k, n_w = (size_t)k * p, n_b = (size_t)p;
        size_t n_in = n_w + n_b, n_out = (size_t)m * p;

        auto t0 = Clock::now();
        vector<double> raw = lcg_dyadic(20260030LL, n_x + 2 * n_in + n_out, 256.0);
        vector<double> X(raw.begin(), raw.begin() + n_x);
        vector<double> wb(raw.begin() + n_x, raw.begin() + n_x + n_in);
        vector<double> dwb(raw.begin() + n_x + n_in, raw.begin() + n_x + 2 * n_in);
        vector<double> cotZ(raw.begin() + n_x + 2 * n_in, raw.end());
        if (basis_idx >= 0) {
            if (workload == "tensor_jvp") {
                if ((size_t)basis_idx >= n_in) return 2;
                std::fill(dwb.begin(), dwb.end(), 0.0);
                dwb[(size_t)basis_idx] = 1.0;
            } else {
                if ((size_t)basis_idx >= n_out) return 2;
                std::fill(cotZ.begin(), cotZ.end(), 0.0);
                cotZ[(size_t)basis_idx] = 1.0;
            }
        }
        auto t1 = Clock::now();
        cold_setup_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();

        auto t2 = Clock::now();
        vector<AD> ax(wb.begin(), wb.end());
        vector<AD> adyn(X.begin(), X.end());
        CppAD::Independent(ax, 0, false, adyn);
        vector<AD> ay(n_out);
        for (int i = 0; i < m; ++i) {
            for (int j = 0; j < p; ++j) {
                AD acc = 0.0;
                for (int t = 0; t < k; ++t) {
                    acc += adyn[(size_t)i * k + t] * ax[(size_t)t * p + j];
                }
                ay[(size_t)i * p + j] = CppAD::tanh(acc + ax[n_w + j]);
            }
        }
        CppAD::ADFun<double> f(ax, ay);
        f.optimize();
        auto t3 = Clock::now();
        trace_compile_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t3 - t2).count();

        vector<double> z(n_out), dvec;
        bool is_jvp = (workload == "tensor_jvp");
        auto t4 = Clock::now();
        f.new_dynamic(X);
        z = f.Forward(0, wb);
        dvec = is_jvp ? f.Forward(1, dwb) : f.Reverse(1, cotZ);
        guard_sink = consume_vec(z) + consume_vec(dvec);
        auto t5 = Clock::now();
        first_exec_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t5 - t4).count());

        for (int r = 0; r < warmup; ++r) {
            f.new_dynamic(X);
            z = f.Forward(0, wb);
            dvec = is_jvp ? f.Forward(1, dwb) : f.Reverse(1, cotZ);
            guard_sink += consume_vec(z) + consume_vec(dvec);
        }

        auto t6 = Clock::now();
        for (int r = 0; r < iters; ++r) {
            f.new_dynamic(X);
            z = f.Forward(0, wb);
            dvec = is_jvp ? f.Forward(1, dwb) : f.Reverse(1, cotZ);
            sink += consume_vec(z) + consume_vec(dvec);
        }
        guard_sink = sink;
        auto t7 = Clock::now();
        warmed_total_ns = std::max(1LL, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(t7 - t6).count());

        tape_bytes = f.Memory();
        size_op = f.size_op();
        size_var = f.size_var();
        final_outputs.reserve(z.size() + dvec.size());
        final_outputs.insert(final_outputs.end(), z.begin(), z.end());
        final_outputs.insert(final_outputs.end(), dvec.begin(), dvec.end());
    } else {
        return 2;
    }

    (void)guard_sink;
    std::printf("cold_setup_ns %lld\n", cold_setup_ns);
    std::printf("trace_compile_ns %lld\n", trace_compile_ns);
    std::printf("first_exec_ns %lld\n", first_exec_ns);
    std::printf("warmed_total_ns %lld\n", warmed_total_ns);
    std::printf("warmup %d\n", warmup);
    std::printf("iters %d\n", iters);
    std::printf("sink %.17g\n", sink);
    std::printf("vm_hwm_kib %lld\n", read_vm_hwm_kib());
    std::printf("metric cppad_tape_bytes %zu\n", tape_bytes);
    std::printf("metric cppad_size_op %zu\n", size_op);
    std::printf("metric cppad_size_var %zu\n", size_var);
    std::printf("metric glibc_heap_bytes %zu\n", read_heap_bytes());
    std::printf("OUTPUTS %zu\n", final_outputs.size());
    for (double v : final_outputs) std::printf("%.17g\n", v);
    return 0;
}
#endif

int main(int argc, char** argv) {
    if (argc >= 2 && std::strcmp(argv[1], "--baseline") == 0) {
        return run_baseline();
    }
    if (argc >= 2 && std::strcmp(argv[1], "--ad") == 0) {
#ifdef USE_CPPAD
        if (argc != 8) return 2;
        return run_ad_cppad(argv[2], argv[3], argv[4],
                            std::atoi(argv[5]), std::atoi(argv[6]), std::atoi(argv[7]));
#else
        return 3;
#endif
    }
    // Preserved legacy stdin protocol (<n> <second>) for historical/Windows series.
    int n, second;
    if (std::scanf("%d %d", &n, &second) != 2 || n < 2 || n > 8192) return 1;
    vector<double> x(n), v(n), out(n), weight(1, 1.);
    for (int i = 0; i < n; i++) {
        x[i] = (i * 17 % 127 - 63) / 64.;
        v[i] = (i * 11 % 61 - 30) / 32.;
    }
#ifdef USE_CPPAD
    using AD = CppAD::AD<double>;
    vector<AD> inputs(x.begin(), x.end());
    CppAD::Independent(inputs);
    vector<AD> y = {rosenbrock(inputs)};
    CppAD::ADFun<double> f(inputs, y);
    f.optimize();
#else
    vector<adouble> inputs(n);
    trace_on(1);
    for (int i = 0; i < n; i++) inputs[i] <<= x[i];
    adouble y = rosenbrock(inputs);
    double value;
    y >>= value;
    trace_off();
#endif
    for (int k = 0; k < 2; k++) {
        auto start = Clock::now();
#ifdef USE_CPPAD
        f.Forward(0, x);
        if (second) {
            f.Forward(1, v);
            auto grad = f.Reverse(2, weight);
            for (int j = 0; j < n; j++) out[j] = grad[2 * j + 1];
        } else out = f.Reverse(1, weight);
#else
        int ok = second ? hess_vec(1, n, x.data(), v.data(), out.data())
                        : gradient(1, n, x.data(), out.data());
        if (ok < 0) return 2;
#endif
        auto elapsed = std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now() - start);
        std::printf("%lld\n", (long long)elapsed.count());
        for (double z : out) std::printf("%.17g\n", z);
    }
}
