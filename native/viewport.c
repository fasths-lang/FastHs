/* Perspective, two-sided, opaque RGBA8 triangle rasterizer for Graphics.Viewport.
   Inputs are view-space coordinates with positive z forward. All arrays are
   caller-owned, mutually disjoint and sized by the FastHs wrapper. */
#include <stdint.h>

typedef int64_t I;
typedef struct { double x,y,z; } P;
typedef struct { I x,y; double d,sx,sy; } Screen;
typedef struct {
    int w,h;
    double f,near_z,far_z;
    double *depth;
    uint32_t *pixels;
} Camera;

static double distance_to_plane(P p,int plane,const Camera *c) {
    switch (plane) {
    case 0: return p.z-c->near_z;
    case 1: return c->far_z-p.z;
    case 2: return p.z*c->w*.5+p.x*c->f;
    case 3: return p.z*c->w*.5-p.x*c->f;
    case 4: return p.z*c->h*.5+p.y*c->f;
    default:return p.z*c->h*.5-p.y*c->f;
    }
}
static int clip(const P *a,int n,P *o,int plane,const Camera *c) {
    int k=0;
    P p=a[n-1];
    double d=distance_to_plane(p,plane,c);
    for (int i=0;i<n;i++) {
        P q=a[i];
        double e=distance_to_plane(q,plane,c);
        if ((d<0)!=(e<0)) {
            if (k==12) return 0;
            double t=d/(d-e),s=e/(e-d);
            P v={s*p.x+t*q.x,s*p.y+t*q.y,s*p.z+t*q.z};
            if (!plane) v.z=c->near_z;
            if (plane==1) v.z=c->far_z;
            o[k++]=v;
        }
        if (e>=0) {
            if (k==12) return 0;
            o[k++]=q;
        }
        p=q; d=e;
    }
    return k;
}
static inline I fixed(double x,int limit) {
    return x<=0 ? 0 : x>=limit ? (I)limit*256 : (I)(x*256+.5);
}
static inline Screen project(P p,const Camera *c) {
    double d=1/p.z;
    double sx=c->w*.5+c->f*p.x*d,sy=c->h*.5-c->f*p.y*d;
    return (Screen){fixed(sx,c->w),fixed(sy,c->h),d,sx,sy};
}
static inline I min3(I x,I y,I z) { I t=x<y?x:y; return t<z?t:z; }
static inline I max3(I x,I y,I z) { I t=x>y?x:y; return t>z?t:z; }
static inline I edge(Screen a,Screen b,I x,I y) {
    return (b.x-a.x)*(y-a.y)-(b.y-a.y)*(x-a.x);
}
static inline I bias(Screen a,Screen b) {
    return b.y<a.y || (a.y==b.y && b.x>a.x) ? 0 : -1;
}

/* 8 subpixel bits and 16,384-pixel extents keep all edges inside int64.
   Half-open shared edges make a tessellated surface independent of draw order. */
static void triangle(const Camera *c,Screen a,Screen b,Screen t,uint32_t color) {
    I area=edge(a,b,t.x,t.y);
    if (!area) return;
    if (area<0) { Screen tmp=b; b=t; t=tmp; area=-area; }
    I x0=(min3(a.x,b.x,t.x)+127)/256, y0=(min3(a.y,b.y,t.y)+127)/256;
    I x1=(max3(a.x,b.x,t.x)+128)/256, y1=(max3(a.y,b.y,t.y)+128)/256;
    I dx0=(b.y-t.y)*256,dx1=(t.y-a.y)*256,dx2=(a.y-b.y)*256;
    I m0=bias(b,t),m1=bias(t,a),m2=bias(a,b);
    /* Snap coverage, never the depth plane. In narrow clipped triangles
       quantizing interpolation coordinates can change which surface wins. */
    double ux=b.sx-a.sx,uy=b.sy-a.sy,vx=t.sx-a.sx,vy=t.sy-a.sy;
    double det=ux*vy-uy*vx;
    if (__builtin_fabs(det)<1e-16) return;
    double gx=((b.d-a.d)*vy-(t.d-a.d)*uy)/det;
    double gy=((t.d-a.d)*ux-(b.d-a.d)*vx)/det;
    double minZ=1/c->far_z,maxZ=1/c->near_z;
    for (I y=y0;y<y1;y++) {
        I sx=x0*256+128,sy=y*256+128;
        I e0=edge(b,t,sx,sy),e1=edge(t,a,sx,sy),e2=area-e0-e1;
        double base=a.d+((double)y+.5-a.sy)*gy;
        I p=y*c->w+x0;
        for (I x=x0;x<x1;x++,p++,e0+=dx0,e1+=dx1,e2+=dx2) {
            if (((e0+m0)|(e1+m1)|(e2+m2))<0) continue;
            double z=base+((double)x+.5-a.sx)*gx;
            z=z<minZ?minZ:z>maxZ?maxZ:z;
            if (z>c->depth[p]) { c->depth[p]=z; c->pixels[p]=color; }
        }
    }
}

/* Packed colors occupy an integer word in the otherwise binary64 records. */
static uint32_t color_at(const double *word) {
    uint64_t bits;
    __builtin_memcpy(&bits,word,sizeof(bits));
    return (uint32_t)bits;
}
I hs3_raster(I input,I n,I params,I depth,I pixels,I w,I h) {
    if (!input || !params || !depth || !pixels || ((input|params|depth|pixels)&7) ||
        n<0 || n>10000000) return 0;
    const double *v=(const double *)(uintptr_t)params;
    if (!(w>=1 && w<=16384 && h>=1 && h<=16384 && v[0]>0 && v[0]<=1e12 &&
          v[1]>=1e-10 && v[2]>v[1] && v[2]<=1e15)) return 0;
    Camera c={(int)w,(int)h,v[0],v[1],v[2],(double *)(uintptr_t)depth,
              (uint32_t *)(uintptr_t)pixels};
    uint32_t bg=color_at(v+3);
    for (int j=0;j<c.w*c.h;j++) { c.depth[j]=0; c.pixels[j]=bg; }
    const double *r=(const double *)(uintptr_t)input;
    for (I i=0;i<n;i++,r+=10) {
        for (int k=0;k<9;k++) if (!(__builtin_fabs(r[k])<=1e20)) return 0;
        P a[12],b[12];
        a[0]=(P){r[0],r[1],r[2]};
        a[1]=(P){r[3],r[4],r[5]};
        a[2]=(P){r[6],r[7],r[8]};
        int count=3;
        for (int plane=0;plane<6 && count>=3;plane+=2) {
            count=clip(a,count,b,plane,&c);
            if (count>=3) count=clip(b,count,a,plane+1,&c);
        }
        if (count<3) continue;
        Screen first=project(a[0],&c), prev=project(a[1],&c);
        for (int k=2;k<count;k++) {
            Screen next=project(a[k],&c);
            triangle(&c,first,prev,next,color_at(r+9));
            prev=next;
        }
    }
    return 1;
}
