// Eigen, single thread. The input matrices are assembled outside the timers.
#include <Eigen/Eigenvalues>
#include <Eigen/Sparse>
#include <chrono>
#include <cstdio>
#include <vector>
#include <cmath>
using namespace Eigen;
using Clock = std::chrono::steady_clock;
static long long ns(Clock::duration d) {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(d).count();
}
static double checksum(const VectorXd &x) {
    double s=0;
    for (int i=0;i<x.size();++i) s+=x[i]*(1+i%37);
    return s;
}
int main() {
    int task, n;
    if (scanf("%d%d",&task,&n)!=2 || task<0 || task>4 || (task==4 && n!=1024 && n!=4096) || n<1 || n>262144 || (!task && n>512))
        return 1;
    if (!task) {
        MatrixXd a(n,n);
        for (int i=0;i<n;++i) for (int j=0;j<n;++j)
            a(i,j) = (19*i*j + 971*i + 523*j + 11*j*j)%4093/2048.0-1;
        for (int r=0;r<6;++r) {
            auto start=Clock::now();
            RealSchur<MatrixXd> factor(a);
            auto end=Clock::now();
            if (factor.info()!=Success) return 2;
            double e=(factor.matrixU()*factor.matrixT()*factor.matrixU().transpose()-a).norm();
            printf("%lld\n0\n%.17g\n%.17g\n",ns(end-start),e,factor.matrixT().trace());
        }
        return 0;
    }
    std::vector<Triplet<double>> triples;
    VectorXd b(n);
    for (int i=0;i<n;++i) {
        b[i]=1+(i%19)/32.0;
        if (task==4) {
            int w=n==1024 ? 32 : 64;
            triples.emplace_back(i,i,5.);
            if (i>=w) triples.emplace_back(i,i-w,-1.);
            if (i%w) triples.emplace_back(i,i-1,-1.);
            if ((i+1)%w) triples.emplace_back(i,i+1,-1.);
            if (i+w<n) triples.emplace_back(i,i+w,-1.);
            continue;
        }
        triples.emplace_back(i,i,4.);
        if (i) triples.emplace_back(i,i-1,-1.);
        if (i+1<n) triples.emplace_back(i,i+1,task==3 ? -0.5 : -1.);
    }
    // Native column storage for LDLT, row storage for Krylov.
    SparseMatrix<double> a(n,n);
    a.setFromTriplets(triples.begin(),triples.end());
    SparseMatrix<double,RowMajor> rows=a;
    const double rel=1e-8/b.norm();
    for (int r=0;r<6;++r) {
        if (task==1 || task==4) {
            auto start=Clock::now();
            SimplicialLDLT<SparseMatrix<double>,Lower,NaturalOrdering<int>> f(a);
            auto mid=Clock::now();
            if (f.info()!=Success) return 3;
            VectorXd x=f.solve(b);
            auto end=Clock::now();
            printf("%lld\n%lld\n%.17g\n%.17g\n",ns(mid-start),ns(end-mid),(a*x-b).norm(),checksum(x));
        } else {
            auto start=Clock::now();
            VectorXd x;
            if (task==2) {
                ConjugateGradient<decltype(rows),Lower|Upper,IdentityPreconditioner> cg(rows);
                cg.setMaxIterations(128);
                cg.setTolerance(rel);
                x=cg.solve(b);
                if (cg.info()!=Success) return 4;
            } else {
                BiCGSTAB<decltype(rows),IdentityPreconditioner> bi(rows);
                bi.setMaxIterations(128);
                bi.setTolerance(rel);
                x=bi.solve(b);
                if (bi.info()!=Success) return 5;
            }
            auto end=Clock::now();
            printf("%lld\n0\n%.17g\n%.17g\n",ns(end-start),(rows*x-b).norm(),checksum(x));
        }
    }
}
