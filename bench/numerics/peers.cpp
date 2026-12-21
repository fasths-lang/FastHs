// One executable per vendor BLAS. Use their LP64 C interface.
#include <boost/math/differentiation/autodiff.hpp>
#include <boost/math/quadrature/gauss_kronrod.hpp>
#ifndef FASTHS_BENCH_NO_GSL
#include <gsl/gsl_integration.h>
#include <gsl/gsl_deriv.h>
#endif
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <string>
#include <memory>

void matrix_or_price(int,int,const std::string&);
using Clock = std::chrono::steady_clock;
using namespace boost::math::differentiation;
using namespace boost::math::quadrature;
static double integrand(double x) { return 1/(1+x*x); }

template<class F>
static double sum(int n, F f) {
    double s=0;
    for(int i=0; i<n; ++i) s+=f(0.25+(i%1024)/2048.);
    return s;
}

static void one(int task, int n, const std::string& peer) {
    auto start=Clock::now(), stop=start;
    double s=0;
    if(task>=3) return matrix_or_price(task,n,peer);
    if(peer=="boost-pair") {
        auto d=[](double y){
            auto x=make_fvar<double,1>(y);
            return (x/(1.+x*x)).derivative(1);
        };
        start=Clock::now();
        int i=0;
        for(;i+1<n;i+=2) {
            s+=d(0.25+(i%1024)/2048.);
            s+=d(0.25+((i+1)%1024)/2048.);
        }
        if(i<n) s+=d(0.25+(i%1024)/2048.);
        stop=Clock::now();
    } else if(peer=="boost") {
        if(task==0) {
            start=Clock::now();
            s=sum(n,[](double y){
                auto x=make_fvar<double,1>(y);
                return (x/(1.+x*x)).derivative(1);
            });
        } else if(task==1) {
            start=Clock::now();
            s=sum(n,[](double x){return gauss<double,8>::integrate(integrand,0.,x);});
        } else {
            start=Clock::now();
            s=sum(n,[](double x){return gauss_kronrod<double,15>::integrate(integrand,0.,x,12,1.e-12);});
        }
        stop=Clock::now();
    } else {
#ifdef FASTHS_BENCH_NO_GSL
        std::abort();
#else
        gsl_function f{[](double x,void*){return integrand(x);},nullptr};
        if(task==0) {
            f.function=[](double x,void*){return x/(1+x*x);};
            start=Clock::now();
            s=sum(n,[&](double x){double v,e;
                if(gsl_deriv_central(&f,x,1.e-4,&v,&e)) std::abort();
                return v;});
            stop=Clock::now();
        } else if(task==1) {
            auto table=gsl_integration_glfixed_table_alloc(8);
            start=Clock::now();
            s=sum(n,[&](double x){return gsl_integration_glfixed(&f,0.,x,table);});
            stop=Clock::now();
            gsl_integration_glfixed_table_free(table);
        } else {
            auto work=gsl_integration_workspace_alloc(255);
            start=Clock::now();
            s=sum(n,[&](double x){double v,e;
                if(gsl_integration_qag(&f,0.,x,1.e-12,0.,255,GSL_INTEG_GAUSS15,work,&v,&e)) std::abort();
                return v;});
            stop=Clock::now();
            gsl_integration_workspace_free(work);
        }
#endif
    }
    std::printf("%lld\n%.17g\n",(long long)std::chrono::duration_cast<std::chrono::nanoseconds>(stop-start).count(),s);
}
int main(int argc,char **argv) {
    int task,n;
    if(argc!=2 || std::scanf("%d%d",&task,&n)!=2 || n<=0 || ((task==3 && n>2000) || (task==6 && n>1000000) || (task==7 && n>256))) return 1;
    const std::string peer=argv[1];
    if (!(((task==0 || task==1 || task==2) && (peer=="boost" || peer=="gsl")) ||
          (task==0 && peer=="boost-pair") ||
          ((task==3 || task==7) && (peer=="eigen" || peer=="mkl" || peer=="blas")) ||
#ifdef FASTHS_BENCH_STD_ERFC
          (task==5 && peer=="erfc") ||
#else
          (task==5 && peer=="quantlib") ||
#endif
          (task==6 && peer=="eigen"))) return 2;
    one(task,n,peer);
    one(task,n,argv[1]);
}
