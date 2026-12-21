/* FastHs CPU path tracer. One caller-owned arena, no per-ray allocation.
   Header: eye, half-width and half-height vectors, view direction, ortho,
   sky, rectangular lamp centre, side, RGB, power, sample start/count,
   path length, first output row, row count, seed. All strides in doubles. */
#include <stdint.h>
typedef int64_t I;
typedef struct { double x,y,z; } V;
typedef struct { V origin,dir; } Ray;
typedef struct { double t,u,v; V normal; const double *surface; int exiting; } Hit;
typedef struct { double *prim,*index,*nodes,*uv,*ops; } Scene;
#define V3(x,y,z) ((V){x,y,z})
#if defined(__clang__) && !defined(__wasm__)
extern double root(double) __asm__("llvm.sqrt.f64");
#else
static inline double root(double x) { return __builtin_sqrt(x); }
#endif
static V read3(const double *a) { return V3(a[0],a[1],a[2]); }
static void put3(double *a,V v) { a[0]=v.x;a[1]=v.y;a[2]=v.z; }
static V add(V a,V b) { return V3(a.x+b.x,a.y+b.y,a.z+b.z); }
static V sub(V a,V b) { return V3(a.x-b.x,a.y-b.y,a.z-b.z); }
static V mul(V a,double t) { return V3(a.x*t,a.y*t,a.z*t); }
static V product(V a,V b) { return V3(a.x*b.x,a.y*b.y,a.z*b.z); }
static double dot(V a,V b) { return a.x*b.x+a.y*b.y+a.z*b.z; }
static V cross(V a,V b) { return V3(a.y*b.z-a.z*b.y,a.z*b.x-a.x*b.z,a.x*b.y-a.y*b.x); }
static double min2(double a,double b) { return a<b?a:b; }
static double max2(double a,double b) { return a>b?a:b; }
static double axis(V d,int k) { return k==0?d.x:k==1?d.y:d.z; }
static V unit(V a) { return mul(a,1/root(max2(1e-32,dot(a,a)))); }
static double rnd(uint32_t *state) {
    uint32_t x=*state;
    x^=x<<13;x^=x>>17;x^=x<<5;*state=x;
    return (x+.5)*(1./4294967296.);
}
static double centre(const double *p,int i) { return p[0]?p[1+i]:(p[1+i]+p[4+i]+p[7+i])/3; }

/* Child nodes occupy consecutive slots. A badly skewed spatial partition
   falls back to a count split. At most 2N-1 nodes and no recursion. */
static int build(Scene s,int n) {
    for (int i=0;i<n;i++) {
        double *p=s.prim+15*i;
        for (int j=0;j<15;j++) if (!(__builtin_fabs(p[j])<=1e7)) return 0;
        if ((p[0]!=0 && p[0]!=1) || (p[0] && p[4]<=0) || p[14]<0) return 0;
        for (int j=10;j<14;j++) if (p[j]<0 || p[j]>1) return 0;
        s.index[i]=i;
    }
    int used=1;
    s.nodes[6]=0;s.nodes[7]=n;
    for (int i=0;i<used;i++) {
        double *b=s.nodes+9*i;
        int from=(int)b[6],end=from+(int)b[7];
        for (int k=0;k<3;k++) { b[k]=1e30;b[k+3]=-1e30; }
        for (int j=from;j<end;j++) {
            const double *p=s.prim+15*(int)s.index[j];
            for (int k=0;k<3;k++) {
                double l=p[0]?p[1+k]-p[4]:min2(p[1+k],min2(p[4+k],p[7+k]));
                double h=p[0]?p[1+k]+p[4]:max2(p[1+k],max2(p[4+k],p[7+k]));
                b[k]=min2(b[k],l);b[k+3]=max2(b[k+3],h);
            }
        }
        b[8]=0;
        if (end-from<=4) continue;
        int k=0,mid=from;
        for (int j=1;j<3;j++) if (b[3+j]-b[j]>b[3+k]-b[k]) k=j;
        double cut=(b[k]+b[3+k])*.5;
        for (int j=from;j<end;j++) {
            int id=(int)s.index[j];
            if (centre(s.prim+15*id,k)<cut) {
                s.index[j]=s.index[mid];s.index[mid++]=id;
            }
        }
        if (4*(mid-from)<end-from || 4*(end-mid)<end-from) mid=(from+end)/2;
        if (used+2>2*n) return 0;
        double *c=s.nodes+9*used;
        c[6]=from;c[7]=mid-from;c[15]=mid;c[16]=end-mid;
        b[8]=used;used+=2;
    }
    return 1;
}
static int bounds(const double *b,Ray r,double limit) {
    double lo=0;
    for (int k=0;k<3;k++) {
        double o=axis(r.origin,k),d=axis(r.dir,k);
        if (__builtin_fabs(d)<1e-16) {
            if (o<b[k] || o>b[3+k]) return 0;
        } else {
            double a=(b[k]-o)/d,z=(b[3+k]-o)/d;
            lo=max2(lo,min2(a,z));limit=min2(limit,max2(a,z));
            if (lo>limit) return 0;
        }
    }
    return 1;
}
static void intersect(const double *p,Ray r,Hit *h) {
    V rel=sub(r.origin,read3(p+1)),normal;
    double t;
    if (p[0]) {
        double b=dot(rel,r.dir),disc=b*b-dot(rel,rel)+p[4]*p[4];
        if (disc<0) return;
        double s=root(disc);
        t=-b-s;
        if (t<=1e-6) t=-b+s;
        if (t<=1e-6 || t>=h->t) return;
        normal=unit(add(rel,mul(r.dir,t))); h->u=normal.x;h->v=normal.y;
    } else {
        V e=sub(read3(p+4),read3(p+1)),f=sub(read3(p+7),read3(p+1));
        V a=cross(r.dir,f);
        double det=dot(a,e);
        if (__builtin_fabs(det)<1e-13) return;
        double u=dot(rel,a)/det;
        if (u<0 || u>1) return;
        V q=cross(rel,e);
        double v=dot(q,r.dir)/det;
        if (v<0 || u+v>1) return;
        t=dot(q,f)/det;
        if (t<=1e-6 || t>=h->t) return;
        normal=unit(cross(e,f)); h->u=u;h->v=v;
    }
    h->t=t;h->surface=p;
    h->exiting=dot(normal,r.dir)>0;
    h->normal=h->exiting?mul(normal,-1):normal;
}
static int closest(Scene s,Ray r,Hit *h,int shadow) {
    int stack[64]={0},size=1;
    while (size) {
        const double *b=s.nodes+9*stack[--size];
        if (!bounds(b,r,h->t)) continue;
        if (b[8]) {
            /* At most 3/4 of 500000 entries survive any split. */
            stack[size++]=(int)b[8];stack[size++]=(int)b[8]+1;
        } else {
            int end=(int)(b[6]+b[7]);
            for (int j=(int)b[6];j<end;j++) {
                intersect(s.prim+15*(int)s.index[j],r,h);
                if (shadow && h->surface) return 1;
            }
        }
    }
    return h->surface!=0;
}
static V cosine_ray(V n,uint32_t *state) {
    double x,y,s;
    do { x=2*rnd(state)-1;y=2*rnd(state)-1;s=x*x+y*y; } while (s>=1);
    V u=unit(cross(n,__builtin_fabs(n.y)<.9?V3(0,1,0):V3(1,0,0)));
    return add(add(mul(u,x),mul(cross(n,u),y)),mul(n,root(1-s)));
}
/* Each mapped primitive has a program offset and three UV pairs. Eight
   lanes per node: opcode, three backwards references, RGB and parameter.
   The terminal node maps base colour, roughness, metal and emission. */
typedef struct { V base; double rough,metal,emit,ior; } Material;
static int programs(Scene s,I n,I ops) {
    for (I i=0;i<ops*8;i++) if (!(__builtin_fabs(s.ops[i])<=1000)) return 0;
    for (I j=0;j<n;j++) {
        double *uv=s.uv+7*j;
        for (int i=0;i<7;i++) if (!(__builtin_fabs(uv[i])<=1e6)) return 0;
        if (uv[0]==-1) continue;
        if (uv[0]<0 || uv[0]!=(I)uv[0]) return 0;
        for (int k=0;;k++) {
            I id=(I)uv[0]+k;
            if (id>=ops || k>16) return 0;
            double *p=s.ops+8*id;
            I op=(I)p[0];
            if (op!=p[0] || op<0 || op>10 || (op && k==16)) return 0;
            int inputs=op==0?4:op==4?3:(op==2||op==5||op==6||op==8)?2:0;
            for (int l=1;l<=inputs;l++) {
                if (!op && l>1 && p[l]==-1) continue;
                if (p[l]<0 || p[l]>=k || (I)p[l]!=p[l]) return 0;
            }
            if (!op) {
                if (p[5]!=0 && (p[5]<1 || p[5]>3)) return 0;
                break;
            }
        }
    }
    return 1;
}
static double sat(double x) { return max2(0,min2(x,1)); }
static I floor_int(double x) { I i=(I)x;return i-(x<i); }
static double noise_cell(int x,int y) {
    uint32_t z=(uint32_t)x*0x9e3779b1u^(uint32_t)y*0x85ebca77u;
    z^=z>>16;z*=0x7feb352du;z^=z>>15;
    return (z>>8)*(1./16777216);
}
static double value_noise(double u,double v) {
    int x=floor_int(u),y=floor_int(v);
    double a=u-x,b=v-y;
    a=a*a*(3-2*a);b=b*b*(3-2*b);
    double l=noise_cell(x,y)*(1-a)+noise_cell(x+1,y)*a;
    double r=noise_cell(x,y+1)*(1-a)+noise_cell(x+1,y+1)*a;
    return l*(1-b)+r*b;
}
static Material shade(Scene s,Hit h,Ray ray) {
    const double *p=h.surface;
    Material m={read3(p+10),p[13],0,p[14],0};
    if (!s.uv) return m;
    const double *uv=s.uv+7*((p-s.prim)/15);
    if (uv[0]<0) return m;
    double a=1-h.u-h.v;
    double u=p[0]?.5+.5*h.u:a*uv[1]+h.u*uv[3]+h.v*uv[5];
    double v=p[0]?.5+.5*h.v:a*uv[2]+h.u*uv[4]+h.v*uv[6];
    V r[16];
    for (int i=0;i<=16;i++) {
        const double *q=s.ops+8*((int)uv[0]+i);
        int op=(int)q[0],x=(int)q[1],y=(int)q[2],z=(int)q[3];
        double f=q[7],t;
        if (!op) {
            m.base=r[x];
            if (y>=0) m.rough=r[y].x;
            if (z>=0) m.metal=r[z].x;
            if (q[4]>=0) m.emit=100*r[(int)q[4]].x;
            m.ior=q[5];
            break;
        }
        V val=read3(q+4);
        if (op==2) val=r[((floor_int(u*f)^floor_int(v*f))&1)?x:y];
        if (op==3) { t=value_noise(u*f,v*f);val=V3(t,t,t); }
        if (op==4) { t=r[z].x;val=add(mul(r[x],1-t),mul(r[y],t)); }
        if (op==5) val=add(r[x],r[y]);
        if (op==6) val=product(r[x],r[y]);
        if (op==7) { t=sat(1+dot(h.normal,ray.dir)); t=t*t*t*t*t;val=V3(t,t,t); }
        if (op==8) val=r[(floor_int(u*f)&1)?x:y];
        if (op==9) val=V3(f,f,f);
        if (op==10) val=add(mul(h.normal,.5),V3(.5,.5,.5));
        r[i]=V3(sat(val.x),sat(val.y),sat(val.z));
    }
    return m;
}

static V path(Scene s,Ray ray,const double *cfg,uint32_t *state) {
    V throughput=V3(1,1,1),color=V3(0,0,0);
    for (int bounce=0;bounce<(int)cfg[24];bounce++) {
        Hit hit={.t=1e30};
        if (!closest(s,ray,&hit,0)) {
            double f=.5+.5*ray.dir.y;
            V sky=V3(.27+.34*f,.30+.46*f,.36+.64*f);
            return add(color,mul(product(throughput,sky),cfg[13]));
        }
        Material mat=shade(s,hit,ray);
        V n=hit.normal,p=add(ray.origin,add(mul(ray.dir,hit.t),mul(n,1e-5)));
        V albedo=mat.base;
        color=add(color,mul(product(throughput,albedo),mat.emit));
        /* One solid dielectric in air. Sample reflection or transmission
           using Schlick's approximation, with total internal reflection. */
        if (mat.ior) {
            double eta=hit.exiting?mat.ior:1/mat.ior,cosine=sat(-dot(ray.dir,n));
            double k=1-eta*eta*(1-cosine*cosine),r=(1-eta)/(1+eta),f=1-cosine;
            double reflectance=mat.ior==1?0:r*r+(1-r*r)*f*f*f*f*f;
            if (k<=0 || rnd(state)<reflectance) {
                ray.dir=add(ray.dir,mul(n,2*cosine));
                ray.origin=p;
            } else {
                ray.dir=unit(add(mul(ray.dir,eta),mul(n,eta*cosine-root(k))));
                ray.origin=sub(p,mul(n,2e-5));
                if (!hit.exiting) throughput=product(throughput,albedo);
            }
            continue;
        }
        /* A normalized mixture of Lambertian and ideal specular lobes.
           Sample the downward-facing area light explicitly on diffuse paths. */
        double mirror=(1-mat.rough)*(1-mat.rough)*.65;
        mirror+=mat.metal*(1-mirror);
        if (cfg[21]>0) {
            V lamp=read3(cfg+14);
            lamp.x+=(rnd(state)-.5)*cfg[17];
            lamp.z+=(rnd(state)-.5)*cfg[17];
            V d=sub(lamp,p);
            double l2=dot(d,d);
            if (l2>1e-10) {
                double length=root(l2);
                d=mul(d,1/length);
                double cosine=dot(n,d);
                if (cosine>0 && d.y>0) {
                    Hit blocker={.t=length-1e-5};
                    if (!closest(s,(Ray){p,d},&blocker,1)) {
                        double weight=cosine*d.y*cfg[17]*cfg[17]*cfg[21]*(1-mirror)/(3.141592653589793*l2);
                        V lit=product(product(throughput,albedo),read3(cfg+18));
                        color=add(color,mul(lit,weight));
                    }
                }
            }
        }
        if (rnd(state)<mirror) {
            ray.dir=sub(ray.dir,mul(n,2*dot(ray.dir,n)));
            double a=.7*(1-mat.metal);
            throughput=product(throughput,add(V3(a,a,a),mul(albedo,1-a)));
        } else {
            ray.dir=cosine_ray(n,state);
            throughput=product(throughput,albedo);
        }
        ray.origin=p;
    }
    return color;
}
I hs3_filter(I addr,I words,I width,I height,I levels);
/* Header(28), primitives(15N), indices(N), BVH(18N), optional UVs(7N)
   and program(8K), followed by the requested band. Progressive calls
   accumulate RGB sums. A filtered frame needs RGB, guides and scratch. */
static I render(I addr,I words,I n,I width,I height,I ops,int prepare,I levels) {
    if (!addr || (addr&7) || n<1 || n>500000 || width<1 || width>8192 ||
        height<1 || height>8192 || words<28) return 0;
    double *c=(double *)(uintptr_t)addr;
    for (int j=0;j<28;j++) if (!(__builtin_fabs(c[j])<=1e8)) return 0;
    for (int j=22;j<28;j++) if (c[j]<0 || c[j]!=(I)c[j]) return 0;
    I start=(I)c[22],samples=(I)c[23],first=(I)c[25],rows=(I)c[26];
    if (c[13]<0 || c[17]<=0 || c[21]<0 || samples<1 || samples>4096 ||
        c[24]<1 || c[24]>32 || rows<1 || first+rows>height ||
        (!prepare && words<28+34*n+3*width*rows)) return 0;
    V eye=read3(c),u=read3(c+3),v=read3(c+6),forward=read3(c+9);
    if (dot(forward,forward)<1e-16 || dot(cross(u,v),cross(u,v))<1e-24) return 0;
    if (ops<0 || ops>65536) return 0;
    I offset=28+34*n,extra=ops?7*n+8*ops:0;
    I stride=prepare==1?0:prepare==2?7:3;
    if (words<offset+extra+stride*width*rows) return 0;
    if (levels && (levels<1 || levels>4 || start || first || rows!=height ||
                   words<offset+extra+13*width*height)) return 0;
    Scene scene={c+28,c+28+15*n,c+28+16*n,ops?c+offset:0,ops?c+offset+7*n:0};
    if (ops && !programs(scene,n,ops)) return 0;
    if (!build(scene,(int)n)) return 0;
    if (prepare==1) return 1;
    double *rgb=c+offset+extra;
    double *guide=levels?rgb+3*width*height:rgb;
    for (I y=first;y<first+rows;y++) for (I x=0;x<width;x++,rgb+=stride) {
        if (prepare==2 || levels) {
            V off=add(mul(u,2*(x+.5)/width-1),mul(v,1-2*(y+.5)/height));
            Ray ray=c[12]?(Ray){add(eye,off),unit(forward)}:(Ray){eye,unit(add(forward,off))};
            Hit hit={.t=1e30};
            if (closest(scene,ray,&hit,0)) {
                put3(guide,hit.normal);guide[3]=hit.t;put3(guide+4,shade(scene,hit,ray).base);
            } else for (int j=0;j<7;j++) guide[j]=0;
            guide+=7;
            if (prepare==2) continue;
        }
        V total=start?read3(rgb):V3(0,0,0);
        for (I i=start;i<start+samples;i++) {
            uint32_t state=(uint32_t)(y*width+x)*0x9e3779b1u+(uint32_t)i*0x85ebca77u+(uint32_t)c[27];
            state^=state>>16;state*=0x7feb352du;state^=state>>15;
            if (!state) state=1;
            double dx=2*(x+rnd(&state))/width-1;
            double dy=1-2*(y+rnd(&state))/height;
            V offset=add(mul(u,dx),mul(v,dy));
            Ray ray=c[12]?(Ray){add(eye,offset),unit(forward)}:(Ray){eye,unit(add(forward,offset))};
            total=add(total,path(scene,ray,c,&state));
        }
        put3(rgb,levels?mul(total,1./samples):total);
    }
    if (levels) return hs3_filter((I)(uintptr_t)(c+offset+extra),words-offset-extra,width,height,levels);
    return 1;
}
I hs3_trace(I addr,I words,I n,I width,I height) {
    return render(addr,words,n,width,height,0,0,0);
}
I hs3_graph(I addr,I words,I n,I width,I height,I ops) {
    return render(addr,words,n,width,height,ops,0,0);
}
I hs3_prepare(I addr,I words,I n,I width,I height,I ops,I guides) {
    return render(addr,words,n,width,height,ops,guides?2:1,0);
}
/* One complete frame. Reuse the BVH for centre rays and path samples.
   A filtered output is already normalised and should use hs3_tone(...,1,...). */
I hs3_frame(I addr,I words,I n,I width,I height,I ops,I levels) {
    return render(addr,words,n,width,height,ops,0,levels);
}
/* Edge-aware a-trous filter. Linear RGB, centre-ray guides (normal,
   depth, albedo), and one RGB scratch plane. No mixing sky and surface. */
I hs3_filter(I addr,I words,I width,I height,I levels) {
    if (!addr || (addr&7) || width<1 || width>8192 || height<1 || height>8192 ||
        levels<1 || levels>4 || words<13*width*height) return 0;
    I count=width*height;
    double *src=(double *)(uintptr_t)addr,*guide=src+3*count,*dst=guide+7*count;
    for (I i=0;i<10*count;i++) if (!(__builtin_fabs(src[i])<=1e30)) return 0;
    for (int pass=0;pass<levels;pass++) {
        int step=1<<pass;
        for (I y=0;y<height;y++) for (I x=0;x<width;x++) {
            I i=y*width+x;
            double *g=guide+7*i;
            V center=read3(src+3*i),sum=mul(center,4);
            double weight=4;
            for (int v=-1;v<=1;v++) for (int u=-1;u<=1;u++) {
                I a=x+u*step,b=y+v*step;
                if ((!u&&!v)||a<0||a>=width||b<0||b>=height) continue;
                I j=b*width+a;
                double *other=guide+7*j;
                if ((g[3]==0)!=(other[3]==0)) continue;
                V dn=sub(read3(g),read3(other)),dc=sub(read3(g+4),read3(other+4));
                double dz=(g[3]-other[3])/(.0001+.015*step*__builtin_fabs(g[3]));
                V color=read3(src+3*j),delta=sub(color,center);
                double cost=24*dot(dn,dn)+100*dot(dc,dc)+dz*dz+
                            (1+pass)*dot(delta,delta)/(.05+dot(center,center)+dot(color,color));
                double w=(u&&v?1:2)/(1+cost);
                sum=add(sum,mul(color,w));weight+=w;
            }
            put3(dst+3*i,mul(sum,1/weight));
        }
        double *tmp=src;src=dst;dst=tmp;
    }
    if (levels&1) for (I i=0;i<3*count;i++) dst[i]=src[i];
    return 1;
}

I hs3_tone(I src,I pixels,I samples,I output) {
    if (!src || (src&7) || !output || pixels<1 || pixels>8192*8192 || samples<1) return 0;
    double *rgb=(double *)(uintptr_t)src;
    unsigned char *p=(unsigned char *)(uintptr_t)output;
    /* Keep the final three-channel packing in the scalar FastHs ABI. */
#ifdef __clang__
#pragma clang loop vectorize(disable) interleave(disable)
#endif
    for (I i=0;i<pixels;i++) {
        for (int k=0;k<3;k++) {
            double c=max2(0,min2(*rgb++/samples,1e20));
            *p++=(unsigned char)(255*root(c/(1+c))+.5);
        }
        *p++=255;
    }
    return 1;
}
