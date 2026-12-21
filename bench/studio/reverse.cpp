#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <vector>
#ifdef USE_CPPAD
#include <cppad/cppad.hpp>
#else
#include <adolc/adolc.h>
#endif
using Clock = std::chrono::steady_clock;
using std::vector;

template<class T> T rosenbrock(const vector<T>& x) {
    T y=0.;
    for(size_t i=0;i+1<x.size();++i) {
        T a=x[i+1]-x[i]*x[i], b=1.-x[i];
        y+=100.*(a*a)+b*b;
    }
    return y;
}
int main() {
    int n,second;
    if(std::scanf("%d %d",&n,&second)!=2 || n<2 || n>8192) return 1;
    vector<double> x(n),v(n),out(n),weight(1,1.);
    for(int i=0;i<n;i++) {
        x[i]=(i*17%127-63)/64.;
        v[i]=(i*11%61-30)/32.;
    }
#ifdef USE_CPPAD
    using AD=CppAD::AD<double>;
    vector<AD> inputs(x.begin(),x.end());
    CppAD::Independent(inputs);
    vector<AD> y={rosenbrock(inputs)};
    CppAD::ADFun<double> f(inputs,y);
    f.optimize();
#else
    vector<adouble> inputs(n);
    trace_on(1);
    for(int i=0;i<n;i++) inputs[i]<<=x[i];
    adouble y=rosenbrock(inputs);
    double value;
    y>>=value;
    trace_off();
#endif
    for(int k=0;k<2;k++) {
        auto start=Clock::now();
#ifdef USE_CPPAD
        f.Forward(0,x);
        if(second) {
            f.Forward(1,v);
            auto grad=f.Reverse(2,weight);
            for(int j=0;j<n;j++) out[j]=grad[2*j+1];
        } else out=f.Reverse(1,weight);
#else
        int ok=second?hess_vec(1,n,x.data(),v.data(),out.data())
                     :gradient(1,n,x.data(),out.data());
        if(ok<0) return 2;
#endif
        auto elapsed=std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now()-start);
        std::printf("%lld\n",(long long)elapsed.count());
        for(double z:out) std::printf("%.17g\n",z);
    }
}
