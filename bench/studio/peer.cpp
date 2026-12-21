// Linux x86-64. All implementations use separate input and output arrays.
#include <boost/math/differentiation/autodiff.hpp>
#include <Eigen/Core>
#include <immintrin.h>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <cinttypes>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>

using std::size_t;
using byte = unsigned char;
using Clock = std::chrono::steady_clock;
using namespace boost::math::differentiation;
static inline void barrier() { asm volatile("" ::: "memory"); }
static long long ns(Clock::time_point t) {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now()-t).count();
}
template<bool Dense, bool Fast> inline double derive(size_t i) {
    auto x = make_fvar<double,1>(0.25 + (Dense ? int32_t(i)/8388608. : (i&1023)/2048.));
    auto b = 1. + x*x;
    if constexpr (Fast) {
        double r = 1./b.derivative(0);
        return (x.derivative(1) - (x.derivative(0)*r)*b.derivative(1))*r;
    }
    return (x/b).derivative(1);
}

template<bool Dense, bool Fast, int W>
__attribute__((noinline)) double batch(size_t n) {
    double sums[W]={};
    size_t i=0;
    for (;i+W<=n;i+=W)
        for (int j=0;j<W;++j) sums[j]+=derive<Dense,Fast>(i+j);
    double s=0.;
    for(double x:sums) s+=x;
    for(;i<n;++i) s+=derive<Dense,Fast>(i);
    return s;
}
template<bool Dense> double ad(size_t n,int method) {
    switch(method) {
        case 0: return batch<Dense,false,1>(n);
        case 1: return batch<Dense,false,8>(n);
        case 2: return batch<Dense,true,8>(n);
        case 3: return batch<Dense,false,4>(n);
        case 4: {
            size_t i=0;
            double s=0.;
            for(;i+1<n;i+=2) {
                s+=derive<Dense,false>(i);
                s+=derive<Dense,false>(i+1);
            }
            return i<n ? s+derive<Dense,false>(i) : s;
        }
        default: std::abort();
    }
}

static uint64_t checksum(const byte* data,size_t len) {
    uint64_t s=0;
    for (size_t i=0;i<len;++i) s+=data[i]*(1+(i&255));
    return s;
}
static void input(byte* a,size_t len,int seed,bool pre) {
    for(size_t i=0;i<len;++i) a[i]=(i*37+(i>>4)+seed)&255;
    if(pre) for(size_t i=0;i<len;i+=4)
        for(int j=0;j<3;++j) a[i+j]=(a[i+j]*a[i+3]+127)/255;
}
static inline __m256i load(const byte* a) {
    return _mm256_loadu_si256(reinterpret_cast<const __m256i*>(a));
}
static inline void store(byte* dst,__m256i v) {
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(dst),v);
}
template<bool Over>
__attribute__((noinline)) static void pixels(const byte* __restrict a,const byte* __restrict b,
                                             byte* __restrict out,size_t len,bool simd) {
    size_t i=0;
    if(simd) {
        const auto alpha=_mm256_setr_epi8(3,3,3,3,7,7,7,7,11,11,11,11,15,15,15,15,
                                           3,3,3,3,7,7,7,7,11,11,11,11,15,15,15,15);
        auto scale=[](__m256i x,__m256i y){
            auto t=_mm256_add_epi16(_mm256_mullo_epi16(x,y),_mm256_set1_epi16(128));
            return _mm256_mulhi_epu16(t,_mm256_set1_epi16(257));
        };
        auto zero=_mm256_setzero_si256();
        for(;i+32<=len;i+=32) {
            auto src=load(a+i), dst=Over?load(b+i):src;
            auto v=_mm256_shuffle_epi8(src,alpha);
            auto w=Over?_mm256_xor_si256(v,_mm256_set1_epi8(-1))
                       :_mm256_or_si256(v,_mm256_set1_epi32(0xff000000));
            auto x=scale(_mm256_unpacklo_epi8(dst,zero),_mm256_unpacklo_epi8(w,zero));
            auto y=scale(_mm256_unpackhi_epi8(dst,zero),_mm256_unpackhi_epi8(w,zero));
            auto q=_mm256_packus_epi16(x,y);
            store(out+i,Over?_mm256_adds_epu8(src,q):q);
        }
    }
    for(;i<len;i+=4) {
        int weight=a[i+3];
        for(int j=0;j<4;++j)
            out[i+j]=Over?std::min(255,a[i+j]+(b[i+j]*(255-weight)+127)/255)
                         :(j==3?weight:(a[i+j]*weight+127)/255);
    }
}
template<bool Over, bool Straight=false>
__attribute__((noinline)) static void wide(const byte* __restrict a,const byte* __restrict b,
                                             byte* __restrict out,size_t len,bool simd) {
    size_t i=0;
    if(simd) {
        const auto alpha=_mm256_setr_epi8(3,-1,3,-1,7,-1,7,-1,11,-1,11,-1,15,-1,15,-1,
                                           3,-1,3,-1,7,-1,7,-1,11,-1,11,-1,15,-1,15,-1);
        auto scale=[](__m256i x,__m256i y){
            auto t=_mm256_add_epi16(_mm256_mullo_epi16(x,y),_mm256_set1_epi16(128));
            return _mm256_mulhi_epu16(t,_mm256_set1_epi16(257));
        };
        auto byteMask=_mm256_set1_epi16(255);
        for(;i+32<=len;i+=32) {
            auto src=load(a+i), dst=Over?load(b+i):src;
            auto v=_mm256_shuffle_epi8(src,alpha);
            auto w=Over?_mm256_xor_si256(v,byteMask):v;
            auto z=Over?w:_mm256_or_si256(w,_mm256_set1_epi32(0xff0000));
            if constexpr (Straight) {
                auto rb=scale(_mm256_and_si256(src,byteMask),v);
                auto ga=scale(_mm256_srli_epi16(src,8),_mm256_or_si256(v,_mm256_set1_epi32(0xff0000)));
                src=_mm256_or_si256(rb,_mm256_slli_epi16(ga,8));
            }
            auto x=scale(_mm256_and_si256(dst,byteMask),w);
            auto y=scale(_mm256_srli_epi16(dst,8),z);
            auto q=_mm256_or_si256(x,_mm256_slli_epi16(y,8));
            store(out+i,Over?_mm256_adds_epu8(src,q):q);
        }
    }
    for(;i<len;i+=4) {
        int weight=a[i+3];
        for(int j=0;j<4;++j) {
            int pre=j==3?weight:(a[i+j]*weight+127)/255;
            out[i+j]=Over?std::min(255,(Straight?pre:a[i+j])+(b[i+j]*(255-weight)+127)/255):pre;
        }
    }
}
__attribute__((noinline)) static void audio(const byte* __restrict a,const byte* __restrict b,
                                            byte* __restrict out,size_t len,bool simd) {
    size_t i=0;
    if(simd) for(;i+32<=len;i+=32)
        store(out+i,_mm256_adds_epi16(load(a+i),load(b+i)));
    for(;i<len;i+=2) {
        int16_t x,y;
        std::memcpy(&x,a+i,2);
        std::memcpy(&y,b+i,2);
        int16_t v=std::clamp(x+y,-32768,32767);
        std::memcpy(out+i,&v,2);
    }
}
__attribute__((noinline)) static void xyz(const double* __restrict a, double* __restrict out,
                                          const double* __restrict m,size_t n,int mode) {
    if(mode==2) {
        using Points=Eigen::Matrix<double,3,Eigen::Dynamic,Eigen::RowMajor>;
        Eigen::Map<const Points> in(a,3,n);
        Eigen::Map<Points> dest(out,3,n);
        Eigen::Map<const Eigen::Matrix<double,3,4,Eigen::RowMajor>> t(m);
        dest.noalias()=(t.leftCols<3>()*in).colwise()+t.col(3);
        return;
    }
    size_t i=0;
    if(mode==1) {
        for(;i+4<=n;i+=4) {
            auto x=_mm256_loadu_pd(a+i),y=_mm256_loadu_pd(a+n+i),z=_mm256_loadu_pd(a+2*n+i);
            for(int j=0;j<3;++j) {
                auto p=m+4*j;
                __m256d v=x*_mm256_set1_pd(p[0])+y*_mm256_set1_pd(p[1]);
                v+=z*_mm256_set1_pd(p[2]);
                _mm256_storeu_pd(out+j*n+i,v+_mm256_set1_pd(p[3]));
            }
        }
    }
    for(;i<n;++i) for(int j=0;j<3;++j) {
        auto p=m+4*j;
        out[j*n+i]=a[i]*p[0]+a[n+i]*p[1]+a[2*n+i]*p[2]+p[3];
    }
}
int main() {
    int task,method; size_t n;
    if(std::scanf("%d %zu %d",&task,&n,&method)!=3 || task<0 || task>6 || !n || n>8388608)
        return 1;
    if(task<2) {
        for(int t=0;t<2;++t) {
            size_t count=n;
            auto start=Clock::now();
            asm volatile("" : "+r"(count) :: "memory");
            double v=task==0?ad<false>(count,method):ad<true>(count,method);
            asm volatile("" :: "x"(v) : "memory");
            std::printf("%lld\n%.17g\n",ns(start),v);
        }
    } else if(task==5) {
        std::vector<double> a(3*n),out(3*n);
        for(size_t i=0;i<n;++i) {
            a[i]=7*i&255; a[n+i]=3*i&511; a[2*n+i]=11*i&127;
        }
        double m[]={0.75,0.25,0.5,2,-0.5,1,0.125,4,0.25,0.125,1.25,-1};
        for(int t=0;t<2;++t) {
            auto start=Clock::now();
            barrier();
            xyz(a.data(),out.data(),m,n,method);
            barrier();
            auto elapsed=ns(start);
            std::printf("%lld\n%" PRIu64 "\n",elapsed,checksum(reinterpret_cast<const byte*>(out.data()),24*n));
        }
    } else {
        size_t len=(task==4?2:4)*n;
        std::vector<byte> a(len),b(len),out(len);
        input(a.data(),len,29,task==3);
        input(b.data(),len,171,task==3 || task==6);
        for(int t=0;t<2;++t) {
            auto start=Clock::now();
            barrier();
            if(task==4) audio(a.data(),b.data(),out.data(),len,method);
            else if(task==6) wide<true,true>(a.data(),b.data(),out.data(),len,method==3);
            else if(task==3 && method==3) wide<true>(a.data(),b.data(),out.data(),len,true);
            else if(task==2 && method==3) wide<false>(a.data(),b.data(),out.data(),len,true);
            else if(task==3) pixels<true>(a.data(),b.data(),out.data(),len,method);
            else pixels<false>(a.data(),b.data(),out.data(),len,method);
            barrier();
            auto elapsed=ns(start);
            std::printf("%lld\n%" PRIu64 "\n",elapsed,checksum(out.data(),len));
        }
    }
}
