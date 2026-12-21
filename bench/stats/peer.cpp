// FP64 Eigen reductions, standard library transforms and selection.
#include <Eigen/Core>
#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <vector>

using Array = Eigen::ArrayXd;
using clock_type = std::chrono::steady_clock;
int main(int argc, char **argv) {
    if (argc != 3) return 1;
    const int n = std::atoi(argv[1]), rounds = std::atoi(argv[2]);
    if (n < 3 || rounds < 1) return 1;
    Array x(n), y(n);
    for (long long i=0; i<n; ++i) {
        x[i] = ((i*7919+73)%65521)/8192.-4;
        y[i] = .375*x[i]+((i*24593+53)%131071)/16384.-4;
    }
    for (int k=0; k<=6; ++k) for (int j=0; j<rounds; ++j) {
        Array output;
        double value = 0;
        std::array<long long,64> hist;
        auto start = clock_type::now();
        if (k==0) {
            double m = x.mean();
            value = m+(x-m).square().sum()/(n-1);
        } else if (k==1 || k==2) {
            double a = x.mean(), b = y.mean();
            double xx = (x-a).square().sum(), xy = ((x-a)*(y-b)).sum();
            if (k==1) value = xy/std::sqrt(xx*(y-b).square().sum());
            else value = b-a*(xy/xx)+xy/xx;
        } else if (k==3) {
            output = (-.5*x.square()).exp()*0.39894228040143268;
        } else if (k==4) {
            output = x.unaryExpr([](double v){ return .5*std::erfc(-v*.70710678118654752); });
        } else if (k==5) {
            hist.fill(0);
            for (double v : x) {
                if (!(v>=-4 && v<=4)) return 2;
                int i = std::max(0,int(std::ceil((v+4)*8))-1);
                ++hist[i];
            }
        } else {
            output = x;
            auto m = output.begin()+n/2;
            std::nth_element(output.begin(),m,output.end());
            value = n%2 ? *m : (*m+*std::max_element(output.begin(),m))*.5;
        }
        auto t = std::chrono::duration_cast<std::chrono::nanoseconds>(clock_type::now()-start).count();
        if (k==3 || k==4) value = output.sum();
        if (k==5) for (int i=0; i<64; ++i) value += (i+1)*hist[i];
        std::printf("%d %lld %.17g\n", k, (long long)t, value);
    }
}
