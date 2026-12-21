// One executable per vendor BLAS. Use their LP64 C interface.
#include <Eigen/Dense>
#include <Eigen/Sparse>
#ifdef FASTHS_BENCH_STD_ERFC
#include <cmath>
#else
#include <ql/pricingengines/blackformula.hpp>
#endif
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <string>
#include <memory>
#include <vector>

extern "C" void cblas_dgemm(int,int,int,int,int,int,double,const double*,int,
                            const double*,int,double,double*,int);
using Clock = std::chrono::steady_clock;
using RowMatrix = Eigen::Matrix<double,Eigen::Dynamic,Eigen::Dynamic,Eigen::RowMajor>;
extern "C" void dgesdd_(const char*,const int*,const int*,double*,const int*,double*,double*,
                        const int*,double*,const int*,double*,const int*,int*,int*);

template<class F>
static double sum(int n, F f) {
    double s=0;
    for(int i=0; i<n; ++i) s+=f(0.25+(i%1024)/2048.);
    return s;
}

void matrix_or_price(int task,int n,const std::string& peer) {
    auto start=Clock::now(), stop=start;
    double s=0;
    if(task==3) {
        RowMatrix a(n,n),b(n,n);
        for(int i=0;i<n;++i) for(int j=0;j<n;++j) {
            a(i,j)=((31*i+7*j+i*j)%257-128)/128.;
            b(i,j)=((13*i+19*j+i*j)%251-125)/128.;
        }
        start=Clock::now();
        RowMatrix c(n,n);
        if(peer=="eigen") c.noalias()=a*b;
        else cblas_dgemm(101,111,111,n,n,n,1.,a.data(),n,b.data(),n,0.,c.data(),n);
        stop=Clock::now();
        for(int i=0;i<n*n;++i) s+=c.data()[i]*c.data()[i];
    } else if(task==5) {
        double sigma=.25, r=.05, q=.015;
        double fwd=100*std::exp((r-q)*.5-sigma*sigma/12);
        double dev=sigma/std::sqrt(3.), disc=std::exp(-r);
        start=Clock::now();
        s=sum(n,[=](double x) {
#ifdef FASTHS_BENCH_STD_ERFC
            double k=80+40*x, d=std::log(fwd/k)/dev + .5*dev;
            return .5*disc*(fwd*std::erfc(-d/std::sqrt(2.))-k*std::erfc((dev-d)/std::sqrt(2.)));
#else
            return QuantLib::blackFormula(QuantLib::Option::Call,80+40*x,fwd,dev,disc);
#endif
        });
        stop=Clock::now();
    } else if(task==6) {
        Eigen::SparseMatrix<double,Eigen::RowMajor> a(n,n+4);
        a.reserve(n*5);
        for(int i=0;i<n;i++) {
            a.startVec(i);
            for(int j=0;j<5;j++)
                a.insertBack(i,i+j)=(((5*i+j)*7)%61-30)/32.;
        }
        a.finalize();
        Eigen::VectorXd x(n+4);
        for(int i=0;i<n+4;++i) x[i]=((13*i)%97)/128.;
        start=Clock::now();
        Eigen::VectorXd y=a*x;
        stop=Clock::now();
        s=y.squaredNorm();
    } else if(task==7) {
        Eigen::MatrixXd a(2*n,n);
        for(int i=0;i<2*n;++i) for(int j=0;j<n;++j)
            a(i,j)=((31*i+7*j+i*j)%257-128)/128.;
        if (peer!="eigen") {
            int m=2*n, lwork=-1, status=0;
            std::vector<int> indices(8*n);
            Eigen::VectorXd sigma(n);
            Eigen::MatrixXd u(m,n), vt(n,n);
            double query;
            auto decompose=[&](double *w) {
                dgesdd_("S",&m,&n,a.data(),&m,sigma.data(),u.data(),&m,vt.data(),&n,
                        w,&lwork,indices.data(),&status);
                if(status) std::abort();
            };
            decompose(&query);
            lwork=static_cast<int>(query);
            auto work=std::make_unique<double[]>(lwork);
            start=Clock::now();
            decompose(work.get());
            stop=Clock::now();
            s=u.squaredNorm()+vt.squaredNorm()+sigma.sum();
        } else {
            start=Clock::now();
            Eigen::JacobiSVD<Eigen::MatrixXd> svd(a,Eigen::ComputeThinU|Eigen::ComputeThinV);
            stop=Clock::now();
            s=svd.matrixU().squaredNorm()+svd.matrixV().squaredNorm()+svd.singularValues().sum();
        }
    } else std::abort();
    std::printf("%lld\n%.17g\n",(long long)std::chrono::duration_cast<std::chrono::nanoseconds>(stop-start).count(),s);
}
