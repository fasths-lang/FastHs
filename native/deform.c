/* Region-owned, double precision XPBD and skeletal skinning. The ABI takes
   the number of available doubles, including all scratch lanes. */
#include <stdint.h>
typedef int64_t I;
typedef struct { double x,y,z; } V;
typedef struct { V v; double w; } Q;
#define V3(x,y,z) ((V){x,y,z})
#if defined(__clang__) && !defined(__wasm__)
extern double root(double) __asm__("llvm.sqrt.f64");
#else
static inline double root(double x) { return __builtin_sqrt(x); }
#endif
static inline V get(const double *p) { return V3(p[0],p[1],p[2]); }
static inline void put(double *p,V v) { p[0]=v.x; p[1]=v.y; p[2]=v.z; }
static inline V add(V a,V b) { return V3(a.x+b.x,a.y+b.y,a.z+b.z); }
static inline V sub(V a,V b) { return V3(a.x-b.x,a.y-b.y,a.z-b.z); }
static inline V mul(V a,double k) { return V3(a.x*k,a.y*k,a.z*k); }
static inline double dot(V a,V b) { return a.x*b.x+a.y*b.y+a.z*b.z; }
static inline V cross(V a,V b) {
    return V3(a.y*b.z-a.z*b.y,a.z*b.x-a.x*b.z,a.x*b.y-a.y*b.x);
}
static int valid(const double *p,int n) {
    for (int i=0;i<n;i++) if (!(__builtin_fabs(p[i])<=1e8)) return 0;
    return 1;
}
static int index_ok(double x,I n) { return x>=0 && x<n && x==(I)x; }
static V rotate(Q q,V r) {
    return add(r,mul(cross(q.v,add(cross(q.v,r),mul(r,q.w))),2));
}
static Q quat(double *p) { return (Q){get(p),p[3]}; }

/* Parent-before-child hierarchy. Pivots and vertex positions are in bind
   space. Each bone is a local rotation around its pivot. Compose the affine
   map once per bone, then blend up to four normalized influences per vertex. */
I hs3_skin(I addr,I words,I bones,I points) {
    if (!addr || (addr&7) || bones<1 || bones>4096 || points<1 || points>1000000 ||
        words<16*bones+14*points) return 0;
    double *p=(double *)(uintptr_t)addr;
    for (I i=0;i<bones;i++) {
        double *b=p+16*i;
        if (!valid(b,8) || (b[0]!=-1 && !index_ok(b[0],i))) return 0;
        V pivot=get(b+1);
        Q q=quat(b+4);
        double len=root(dot(q.v,q.v)+q.w*q.w);
        if (len<1e-12) return 0;
        q.v=mul(q.v,1/len); q.w/=len;
        V t=sub(pivot,rotate(q,pivot));
        if (b[0]>=0) {
            double *parent=p+16*(I)b[0];
            Q a=quat(parent+8);
            t=add(rotate(a,t),get(parent+12));
            q=(Q){add(add(mul(q.v,a.w),mul(a.v,q.w)),cross(a.v,q.v)),
                  a.w*q.w-dot(a.v,q.v)};
        }
        put(b+8,q.v); b[11]=q.w; put(b+12,t);
    }
    double *row=p+16*bones;
    for (I i=0;i<points;i++,row+=14) {
        if (!valid(row,11)) return 0;
        V x=get(row),sum=V3(0,0,0);
        double total=0;
        for (int j=0;j<4;j++) {
            double w=row[7+j];
            if (w==0) continue;
            if (w<0 || !index_ok(row[3+j],bones)) return 0;
            double *b=p+16*(I)row[3+j];
            sum=add(sum,mul(add(rotate(quat(b+8),x),get(b+12)),w));
            total+=w;
        }
        if (total<1e-12) return 0;
        put(row+11,mul(sum,1/total));
    }
    return 1;
}

/* XPBD distance and signed tetrahedral volume. A negative third index
   distinguishes a distance link. A zero inverse mass fixes a particle. */
static void project(double *p,double *c,double hz2) {
    double *node[4]={p+10*(I)c[0],p+10*(I)c[1],0,0};
    V g[4],v=sub(get(node[1]+7),get(node[0]+7));
    double residual;
    int n=c[2]<0 ? 2 : 4;
    if (n==2) {
        double l=root(dot(v,v));
        residual=l-c[4];
        g[1]=l>1e-12 ? mul(v,1/l) : V3(1,0,0);
        g[0]=mul(g[1],-1);
    } else {
        node[2]=p+10*(I)c[2]; node[3]=p+10*(I)c[3];
        V u=sub(get(node[2]+7),get(node[0]+7));
        V w=sub(get(node[3]+7),get(node[0]+7));
        g[1]=mul(cross(u,w),1./6);
        g[2]=mul(cross(w,v),1./6);
        g[3]=mul(cross(v,u),1./6);
        g[0]=mul(add(add(g[1],g[2]),g[3]),-1);
        residual=dot(v,g[1])-c[4];
    }
    double alpha=c[5]*hz2,den=alpha;
    for (int i=0;i<n;i++) den+=node[i][6]*dot(g[i],g[i]);
    if (den<1e-24) return;
    double dl=(-residual-alpha*c[6])/den;
    c[6]+=dl;
    for (int i=0;i<n;i++) {
        double *r=node[i];
        if (r[6]) put(r+7,add(get(r+7),mul(g[i],dl*r[6])));
    }
}
/* Equal and opposite position impulses. Particle positions are predictions,
   so their velocity changes are recovered once after the last projection. */
static void separate(double *a,double wa,double *b,double wb,double dist) {
    V d=sub(get(b),get(a));
    double d2=dot(d,d),w=wa+wb;
    if (d2>=dist*dist || !w) return;
    double len=root(d2);
    V n=len>1e-12?mul(d,1/len):V3(0,1,0);
    V dp=mul(n,(dist-len)/w);
    if (wa) put(a,sub(get(a),mul(dp,wa)));
    if (wb) put(b,add(get(b),mul(dp,wb)));
}
static I cell(double a) {
    I i=(I)a;
    return i-(a<i);
}
static uint32_t bucket(I x,I y,I z,I n) {
    uint32_t h=(uint32_t)x*73856093u^(uint32_t)y*19349663u^(uint32_t)z*83492791u;
    return h%(uint32_t)(2*n);
}
/* Insertion order visits each pair at most once. Compare exact integer
   coordinates after hashing so colliding buckets cannot duplicate impulses. */
static int self_contacts(double *p,I n,double dist,double *table) {
    if (!dist) return 1;
    for (I i=0;i<2*n;i++) table[i]=-1;
    double *nodes=table+2*n;
    for (I i=0;i<n;i++) {
        double *a=p+10*i;
        if (!valid(a+7,3)) return 0;
        I x=cell(a[7]/dist),y=cell(a[8]/dist),z=cell(a[9]/dist);
        for (I u=x-1;u<=x+1;u++) for (I v=y-1;v<=y+1;v++) for (I w=z-1;w<=z+1;w++) {
            I id=(I)table[bucket(u,v,w,n)];
            while (id>=0) {
                double *node=nodes+4*id;
                if (node[1]==u && node[2]==v && node[3]==w) {
                    double *b=p+10*id;
                    separate(a+7,a[6],b+7,b[6],dist);
                }
                id=(I)node[0];
            }
        }
        I key=bucket(x,y,z,n);
        double *node=nodes+4*i;
        node[0]=table[key];node[1]=x;node[2]=y;node[3]=z;table[key]=i;
    }
    return 1;
}

/* Four signed barycentric gradients distribute an equal and opposite
   correction to a vertex and triangle, or the two points on two edges. */
static V at_time(double *a,double t) {
    V x=get(a);
    return add(x,mul(sub(get(a+7),x),t));
}
/* Coplanarity is a cubic in time. Partition it by its derivative so a
   return through the same face cannot hide the first crossing. */
static int crossing_times(V a,V b,V c,V da,V db,V dc,double *times) {
    V n=cross(b,c),dn=add(cross(b,dc),cross(db,c)),dd=cross(db,dc);
    double f0=dot(a,n),f1=dot(da,n)+dot(a,dn);
    double f2=dot(da,dn)+dot(a,dd),f3=dot(da,dd);
    double end=((f3+f2)+f1)+f0;
    /* Bernstein coefficients bound the polynomial on the unit interval. */
    double x=3*f0+f1,y=3*f0+2*f1+f2;
    if ((f0>0 && x>0 && y>0 && end>0) || (f0<0 && x<0 && y<0 && end<0)) return 0;
    double scale=__builtin_fabs(f0)+__builtin_fabs(f1)+__builtin_fabs(f2)+__builtin_fabs(f3);
    if (!scale) return 0;
    double cuts[3],disc=f2*f2-3*f3*f1;
    int k=0,count=0;
    if (disc>0) {
        double q=-f2-(f2<0?-root(disc):root(disc));
        double s=f3?q/(3*f3):0,t=f1/q;
        if (s>t) { double tmp=s;s=t;t=tmp; }
        if (s>0 && s<1) cuts[k++]=s;
        if (t>0 && t<1 && t!=s) cuts[k++]=t;
    }
    cuts[k++]=1;
    double left=0,old=f0;
    for (int j=0;j<k;j++) {
        double right=cuts[j],next=((f3*right+f2)*right+f1)*right+f0;
        if ((old<0 && next>0) || (old>0 && next<0)) {
            double lo=left,hi=right;
            for (int i=0;i<34;i++) {
                double t=(lo+hi)*.5,v=((f3*t+f2)*t+f1)*t+f0;
                if ((old>0 && v>0) || (old<0 && v<0)) lo=t; else hi=t;
            }
            times[count++]=(lo+hi)*.5;
        } else if (right<1 && __builtin_fabs(next)<=scale*1e-14) times[count++]=right;
        left=right;old=next;
    }
    return count;
}
static void feature(double *a,double *b,double *c,double *d,double gap,int edge) {
    double *r[4]={a,b,c,d};
    V p[4],diff[3],velocity[3];
    for (int i=0;i<3;i++) {
        diff[i]=sub(get(r[i]),get(d));
        velocity[i]=sub(sub(get(r[i]+7),get(d+7)),diff[i]);
    }
    double times[4];
    int count=crossing_times(diff[0],diff[1],diff[2],velocity[0],velocity[1],velocity[2],times);
    times[count++]=1;
    for (int step=0;step<count;step++) {
        double time=times[step];
        for (int i=0;i<4;i++) p[i]=at_time(r[i],time);
        V u=edge?sub(p[1],p[0]):sub(p[2],p[1]),v=edge?sub(p[3],p[2]):sub(p[3],p[1]);
        V e=edge?sub(p[2],p[0]):sub(p[0],p[1]),n=cross(u,v);
        double n2=dot(n,n);
        if (n2<=1e-18*dot(u,u)*dot(v,v) || n2<1e-36) continue;
        double side=dot(n,e);
        if (time==1 && side*side>=gap*gap*n2) return;
        double s=dot(cross(e,v),n)/n2,t=dot(cross(u,e),n)/n2;
        double w[4];
        if (edge) {
            t=-t;
            if (s<=0 || s>=1 || t<=0 || t>=1) continue;
            w[0]=1-s;w[1]=s;w[2]=t-1;w[3]=-t;
        } else {
            if (s<0 || t<0 || s+t>1) continue;
            w[0]=1;w[1]=s+t-1;w[2]=-s;w[3]=-t;
        }
        V old=V3(0,0,0),now=old;
        double denom=0;
        for (int j=0;j<4;j++) {
            old=add(old,mul(get(r[j]),w[j]));
            now=add(now,mul(get(r[j]+7),w[j]));
            denom+=w[j]*w[j]*r[j][6];
        }
        if (!denom) return;
        double sign=dot(n,old);
        if (sign==0) sign=dot(n,now);
        n=mul(n,(sign<0?-1:1)/root(n2));
        double depth=gap-dot(n,now);
        if (depth>0) for (int j=0;j<4;j++) {
            double *q=r[j];
            if (q[6]) put(q+7,add(get(q+7),mul(n,depth*w[j]*q[6]/denom)));
        }
        return;
    }
}
/* Sweep and prune triangle pairs on their widest scene axis. Bound both
   start and predicted positions. Each record is [min3,max3,face index]. */
static void surface_contacts(double *p,double *faces,I count,double gap) {
    double *spans=faces+3*count;
    double low[3]={1e30,1e30,1e30},high[3]={-1e30,-1e30,-1e30};
    for (I i=0;i<count;i++) {
        double *r=spans+7*i;
        r[6]=(double)i;
        for (int k=0;k<3;k++) {
            double lo=1e30,hi=-1e30;
            for (int j=0;j<3;j++) {
                double *q=p+10*(I)faces[3*i+j]+k;
                if (*q<lo) lo=*q;
                if (*q>hi) hi=*q;
                if (q[7]<lo) lo=q[7];
                if (q[7]>hi) hi=q[7];
            }
            r[k]=lo;r[k+3]=hi;
            if (lo<low[k]) low[k]=lo;
            if (hi>high[k]) high[k]=hi;
        }
    }
    int axis=0;
    for (int k=1;k<3;k++) if (high[k]-low[k]>high[axis]-low[axis]) axis=k;
    for (I h=count/2;h;h/=2) for (I i=h;i<count;i++) {
        double row[7];
        for (int k=0;k<7;k++) row[k]=spans[7*i+k];
        I j=i;
        while (j>=h && spans[7*(j-h)+axis]>row[axis]) {
            for (int k=0;k<7;k++) spans[7*j+k]=spans[7*(j-h)+k];
            j-=h;
        }
        for (int k=0;k<7;k++) spans[7*j+k]=row[k];
    }
    for (I i=0;i<count;i++) {
        double *a=spans+7*i;
        for (I j=i+1;j<count;j++) {
            double *b=spans+7*j;
            if (b[axis]>a[3+axis]+gap) break;
            int skip=0;
            for (int k=0;k<3;k++) if (b[k]>a[3+k]+gap || a[k]>b[3+k]+gap) skip=1;
            if (skip) continue;
            double *x[3],*y[3];
            for (int k=0;k<3;k++) {
                x[k]=p+10*(I)faces[3*(I)a[6]+k];
                y[k]=p+10*(I)faces[3*(I)b[6]+k];
            }
            for (int k=0;k<3;k++) for (int l=0;l<3;l++) if (x[k]==y[l]) skip=1;
            if (skip) continue;
            for (int k=0;k<3;k++) {
                feature(x[k],y[0],y[1],y[2],gap,0);
                feature(y[k],x[0],x[1],x[2],gap,0);
                for (int l=0;l<3;l++) feature(x[k],x[(k+1)%3],y[l],y[(l+1)%3],gap,1);
            }
        }
    }
}
/* Rigid impulses use the local inertia of the enclosing box. The mesh
   narrow phase supplies its own contact point and response direction. */
static double rigid_response(double *r,double *b,V point,V n,double depth,double limit) {
    Q q=quat(b+20);
    V arm=cross(point,n);
    double m=3*b[6],x=b[7]*b[7],y=b[8]*b[8],z=b[9]*b[9];
    V turn=V3(m*arm.x/(y+z),m*arm.y/(x+z),m*arm.z/(x+y));
    double scale=depth/(r[6]+b[6]+dot(arm,turn));
    if (limit>=0 && scale>limit) scale=limit;
    V dp=mul(rotate(q,n),scale);
    if (r[6]) put(r+7,add(get(r+7),mul(dp,r[6])));
    if (!b[6]) return scale;
    put(b+17,sub(get(b+17),mul(dp,b[6])));
    V rot=mul(rotate(q,turn),-scale),half=mul(rot,.5);
    put(b+24,add(get(b+24),rot));
    V v=add(q.v,add(mul(half,q.w),cross(half,q.v)));
    double w=q.w-dot(half,q.v),len=root(dot(v,v)+w*w);
    put(b+20,mul(v,1/len));b[23]=w/len;
    return scale;
}
static void box_particle(double *r,double *b,double thickness) {
    if (!r[6] && !b[6]) return;
    Q q=quat(b+20),inv={mul(q.v,-1),q.w};
    V delta=sub(get(r+7),get(b+17));
    double d[3],h[3]={b[7],b[8],b[9]},normal[3]={0,0,0};
    put(d,rotate(inv,delta));
    int k=0;
    double nearest=1e30;
    for (int i=0;i<3;i++) {
        double dist=h[i]-__builtin_fabs(d[i]);
        if (dist< -thickness) return;
        if (dist<nearest) { nearest=dist;k=i; }
        if (dist<0) normal[i]=d[i]+(d[i]>0?-h[i]:h[i]);
    }
    V n=get(normal);
    double distance=root(dot(n,n)),depth=thickness-distance;
    if (distance>1e-14) n=mul(n,1/distance);
    else {
        normal[k]=d[k]<0?-1:1;
        n=get(normal);
        depth=thickness+nearest;
    }
    if (depth<=0) return;
    rigid_response(r,b,get(d),n,depth,-1);
}

/* Each rigid mesh has T local triangles, then T indices and 2*T nodes.
   Rebuild once per step, never per particle or solver iteration. */
static int build_mesh(double *mesh,I count) {
    double *order=mesh+9*count,*tree=order+count;
    for (I i=0;i<count;i++) {
        if (!valid(mesh+9*i,9)) return 0;
        order[i]=(double)i;
    }
    tree[6]=0;tree[7]=(double)count;
    I used=1;
    for (I node=0;node<used;node++) {
        double *a=tree+8*node;
        I first=(I)a[6],n=(I)a[7];
        for (int k=0;k<3;k++) { a[k]=1e30;a[k+3]=-1e30; }
        for (I j=first;j<first+n;j++) {
            double *v=mesh+9*(I)order[j];
            for (int i=0;i<9;i++) {
                int k=i%3;
                if (v[i]<a[k]) a[k]=v[i];
                if (v[i]>a[k+3]) a[k+3]=v[i];
            }
        }
        if (n<=6) continue;
        int axis=0;
        for (int k=1;k<3;k++) if (a[k+3]-a[k]>a[axis+3]-a[axis]) axis=k;
        double pivot=1.5*(a[axis]+a[axis+3]);
        I mid=first;
        for (I j=first;j<first+n;j++) {
            double *v=mesh+9*(I)order[j]+axis;
            if (v[0]+v[3]+v[6]<pivot) {
                double tmp=order[mid];order[mid++]=order[j];order[j]=tmp;
            }
        }
        if (4*(mid-first)<n || 4*(first+n-mid)<n) mid=first+n/2;
        if (used+2>2*count) return 0;
        a[6]=(double)used;a[7]=0;
        double *kid=tree+8*used;
        kid[6]=(double)first;kid[7]=(double)(mid-first);
        kid[14]=(double)mid;kid[15]=(double)(first+n-mid);
        used+=2;
    }
    return 1;
}
static V closest_on_triangle(V p,V a,V b,V c,V n,double n2) {
    V ap=sub(p,a),ab=sub(b,a),ac=sub(c,a);
    double s=dot(cross(ap,ac),n),t=dot(cross(ab,ap),n);
    if (s>=0 && t>=0 && s+t<=n2) return sub(p,mul(n,dot(ap,n)/n2));
    V corners[3]={a,b,c},best=a;
    double minimum=dot(ap,ap);
    for (int i=0;i<3;i++) {
        V u=corners[i],e=sub(corners[(i+1)%3],u);
        double f=dot(sub(p,u),e)/dot(e,e);
        V q=add(u,mul(e,f>1?1:f<0?0:f)),d=sub(q,p);
        double d2=dot(d,d);
        if (d2<minimum) { minimum=d2;best=q; }
    }
    return best;
}
typedef struct { double time,depth; V point,normal; } SurfaceHit;
/* The closest point defines a supporting plane of this convex triangle.
   Advance by its clearance divided by normal speed. Includes edges and
   corners, and does not assume a consistently wound or closed solid. */
static void sweep_triangle(V start,V end,double gap,double *tri,SurfaceHit *hit) {
    V a=get(tri),b=get(tri+3),c=get(tri+6),travel=sub(end,start);
    V n=cross(sub(b,a),sub(c,a));
    double n2=dot(n,n);
    if (n2<1e-32) return;
    double t=0;
    for (int i=0;i<28 && t<=1 && t<=hit->time;i++) {
        V p=add(start,mul(travel,t)),q=closest_on_triangle(p,a,b,c,n,n2);
        V d=sub(p,q);
        double length=root(dot(d,d));
        V dir=length>1e-12?mul(d,1/length):mul(n,(dot(n,travel)>0?-1:1)/root(n2));
        if (length<=gap+1e-10) {
            double depth=gap-dot(sub(end,q),dir);
            if (depth>1e-12 && (t<hit->time || depth>hit->depth)) {
                hit->depth=depth;hit->time=t;hit->point=q;hit->normal=dir;
            }
            return;
        }
        double speed=-dot(travel,dir);
        if (speed<=0) return;
        t+=(length-gap)/speed;
    }
}
static void mesh_particle(double *r,double *b,double gap,double *pose,double *mesh,I count) {
    if (!r[6] && !b[6]) return;
    Q old=quat(pose+4),now=quat(b+20);
    old.v=mul(old.v,-1);now.v=mul(now.v,-1);
    V start=rotate(old,sub(get(r),get(pose+1)));
    V end=rotate(now,sub(get(r+7),get(b+17)));
    double lo[3],hi[3];
    put(lo,start);put(hi,end);
    for (int k=0;k<3;k++) {
        if (lo[k]>hi[k]) { double tmp=lo[k];lo[k]=hi[k];hi[k]=tmp; }
        lo[k]-=gap;hi[k]+=gap;
    }
    double *order=mesh+9*count,*tree=order+count;
    SurfaceHit hit={.time=2};
    I stack[64],size=1;
    stack[0]=0;
    while (size) {
        double *node=tree+8*stack[--size];
        if (node[0]>hi[0] || node[1]>hi[1] || node[2]>hi[2] ||
            node[3]<lo[0] || node[4]<lo[1] || node[5]<lo[2]) continue;
        I first=(I)node[6],n=(I)node[7];
        if (!n) {
            stack[size++]=first;stack[size++]=first+1;
        } else {
            for (I i=first;i<first+n;i++)
                sweep_triangle(start,end,gap,mesh+9*(I)order[i],&hit);
        }
    }
    if (!hit.depth) return;
    double impulse=rigid_response(r,b,hit.point,hit.normal,hit.depth,-1);
    V v=sub(end,start),slip=sub(v,mul(hit.normal,dot(v,hit.normal)));
    double length=root(dot(slip,slip));
    if (pose[8]>0 && length>1e-12)
        rigid_response(r,b,hit.point,mul(slip,-1/length),length,impulse*pose[8]);
}

static I soft(I addr,I words,I points,I links,I hz,I iterations,int coupled) {
    if (!addr || (addr&7) || points<1 || points>100000 || links<0 || links>600000 ||
        words<7+10*points+7*links || hz<15 || hz>2000 || iterations<1 || iterations>64) return 0;
    double *cfg=(double *)(uintptr_t)addr,*p=cfg+7,*c=p+10*points;
    if (!valid(cfg,7) || cfg[1]<0 || cfg[1]>1 || cfg[6]<0) return 0;
    I tris=coupled>=2?(I)cfg[5]:0,boxes=coupled>=2?(I)cfg[6]:0;
    I balls=coupled?(I)cfg[3]:0;
    double diameter=coupled?cfg[4]:0;
    double *spheres=c+7*links;
    if (coupled && (balls<0 || balls>16384 || balls!=cfg[3] || cfg[6]!=boxes ||
                    boxes>16384 || tris<0 || tris>200000 || (coupled>=2 && cfg[5]!=tris) ||
                    (diameter!=0 && diameter<.0001) ||
                    words<7+16*points+7*links+11*balls+27*boxes+10*tris)) return 0;
    double *obbs=spheres+11*balls,*faces=obbs+27*boxes;
    /* Optional records after the surface arena: face count, old position,
       old quaternion and friction. A zero face count selects the OBB. */
    double *poses=0,*meshes=0;
    if (coupled==3) {
        I used=7+16*points+7*links+11*balls+36*boxes+10*tris;
        if (words<used) return 0;
        poses=cfg+used-9*boxes;meshes=cfg+used;
        I total=0;
        for (I j=0;j<boxes;j++) {
            double *record=poses+9*j;
            if (!valid(record,9) || record[8]<0 || record[8]>2 ||
                record[0]<0 || record[0]!=(I)record[0]) return 0;
            I count=(I)record[0];
            if (!count) continue;
            Q q=quat(record+4);
            if (__builtin_fabs(dot(q.v,q.v)+q.w*q.w-1)>1e-6 ||
                total+count>500000 || words<used+26*(total+count) ||
                !build_mesh(meshes+26*total,count)) return 0;
            total+=count;
        }
    }
    for (I i=0;i<tris;i++) {
        double *f=faces+3*i;
        for (int j=0;j<3;j++) if (!index_ok(f[j],points) || f[j]==f[(j+1)%3]) return 0;
    }
    for (I i=0;i<boxes;i++) {
        double *b=obbs+27*i;
        if (!valid(b,17) || b[6]<0 || b[7]<.0001 || b[8]<.0001 || b[9]<.0001) return 0;
        Q q=quat(b+10);
        double len=root(dot(q.v,q.v)+q.w*q.w);
        if (len<1e-10) return 0;
        put(b+17,get(b));put(b+20,mul(q.v,1/len));b[23]=q.w/len;
        put(b+24,V3(0,0,0));
    }
    for (I j=0;j<balls;j++) {
        double *s=spheres+11*j;
        if (!valid(s,8) || s[6]<0 || s[7]<=0) return 0;
        put(s+8,get(s));
    }
    double dt=1./hz;
    V center=get(cfg+3);
    for (I i=0;i<points;i++) {
        double *r=p+10*i;
        if (!valid(r,7) || r[6]<0) return 0;
        V x=get(r);
        if (r[6]) x=add(x,mul(add(get(r+3),V3(0,cfg[0]*dt,0)),dt));
        put(r+7,x);
    }
    for (I i=0;i<links;i++) {
        double *r=c+7*i;
        if (!valid(r,6) || r[5]<0) return 0;
        if (r[2]==-1 && (r[3]!=-1 || r[4]<0)) return 0;
        for (int j=0;j<(r[2]==-1?2:4);j++) {
            if (!index_ok(r[j],points)) return 0;
            for (int k=0;k<j;k++) if (r[k]==r[j]) return 0;
        }
        r[6]=0;
    }
    for (int k=0;k<iterations;k++) {
        for (I i=0;i<links;i++) project(p,c+7*((k&1)?links-1-i:i),hz*hz);
        if (coupled && !self_contacts(p,points,diameter,faces+10*tris)) return 0;
        if (tris && diameter) surface_contacts(p,faces,tris,diameter);
        for (I i=0;i<points;i++) {
            double *r=p+10*i;
            I base=0;
            for (I j=0;j<boxes;j++) {
                I count=poses?(I)poses[9*j]:0;
                if (!count) box_particle(r,obbs+27*j,.5*diameter);
                else mesh_particle(r,obbs+27*j,.5*diameter,poses+9*j,meshes+base,count);
                base+=26*count;
            }
            for (I j=0;j<balls;j++) {
                double *s=spheres+11*j;
                separate(r+7,r[6],s+8,s[6],s[7]+.5*diameter);
            }
            if (!r[6]) continue;
            V x=get(r+7),delta=sub(x,center);
            double d2=dot(delta,delta);
            if (!coupled && d2<cfg[6]*cfg[6]) {
                V n=d2>1e-24?mul(delta,1/root(d2)):V3(0,1,0);
                x=add(center,mul(n,cfg[6]));
            }
            if (x.y<cfg[2]) x.y=cfg[2];
            put(r+7,x);
        }
    }
    /* Use scratch only until every candidate state has passed the checks. */
    for (I j=0;j<boxes;j++) {
        double *b=obbs+27*j;
        V v=add(get(b+3),mul(sub(get(b+17),get(b)),hz));
        V spin=add(get(b+14),mul(get(b+24),hz));
        if (!valid(b+17,10) || !(dot(v,v)<=1e16) || !(dot(spin,spin)<=1e16)) return 0;
    }
    for (I j=0;j<balls;j++) {
        double *s=spheres+11*j;
        V v=add(get(s+3),mul(sub(get(s+8),get(s)),hz));
        if (!valid(s+8,3) || !(dot(v,v)<=1e16)) return 0;
    }
    for (I i=0;i<points;i++) {
        double *r=p+10*i;
        V v=mul(sub(get(r+7),get(r)),hz*cfg[1]);
        if (!valid(r+7,3) || !(dot(v,v)<=1e16)) return 0;
    }
    for (I i=0;i<points;i++) {
        double *r=p+10*i;
        V x=get(r+7);
        put(r+3,mul(sub(x,get(r)),hz*cfg[1]));
        put(r,x);
    }
    for (I j=0;j<boxes;j++) {
        double *b=obbs+27*j;
        put(b+3,add(get(b+3),mul(sub(get(b+17),get(b)),hz)));
        put(b+14,add(get(b+14),mul(get(b+24),hz)));
        put(b,get(b+17));put(b+10,get(b+20));b[13]=b[23];
    }
    for (I j=0;j<balls;j++) {
        double *s=spheres+11*j;
        put(s+3,add(get(s+3),mul(sub(get(s+8),get(s)),hz)));
        put(s,get(s+8));
    }
    return 1;
}
I hs3_soft(I addr,I words,I n,I m,I hz,I iterations) {
    return soft(addr,words,n,m,hz,iterations,0);
}
I hs3_couple(I addr,I words,I n,I m,I hz,I iterations) {
    return soft(addr,words,n,m,hz,iterations,1);
}
I hs3_surface(I addr,I words,I n,I m,I hz,I iterations) {
    return soft(addr,words,n,m,hz,iterations,2);
}
I hs3_mesh_step(I addr,I words,I n,I m,I hz,I iterations) {
    return soft(addr,words,n,m,hz,iterations,3);
}

static V aimed(V origin,V point,double distance) {
    V d=sub(point,origin);
    double x=root(dot(d,d));
    return add(origin,x>1e-14?mul(d,distance/x):V3(distance,0,0));
}
/* FABRIK, fixed root. Input contains the target then a chain in increasing
   distance from the root. Each row holds XYZ, segment length and solved XYZ. */
I hs3_ik(I addr,I words,I n,I iterations) {
    if (!addr || (addr&7) || n<2 || n>4096 || words<3+7*n || iterations<1 || iterations>256) return 0;
    double *data=(double *)(uintptr_t)addr,*p=data+3;
    if (!valid(data,3)) return 0;
    V target=get(data),base=get(p);
    double reach=0;
    for (I i=0;i<n;i++) {
        double *q=p+7*i;
        if (!valid(q,3)) return 0;
        put(q+4,get(q));
        if (i>0) {
            V d=sub(get(q),get(q-7));
            q[3]=root(dot(d,d));
            if (q[3]<1e-9) return 0;
            reach+=q[3];
        }
    }
    V to=sub(target,base);
    if (dot(to,to)>=reach*reach) {
        for (I i=1;i<n;i++) {
            double *q=p+7*i;
            put(q+4,aimed(get(q-3),target,q[3]));
        }
        return 1;
    }
    /* A completely straight chain pointing at an interior goal is a
       singular starting pose. Seed one bend in a deterministic plane. */
    V axis=sub(get(p+7),base);
    V d=cross(axis,to);
    int straight=dot(d,d)<1e-18;
    for (I i=2;i<n && straight;i++) {
        V e=cross(axis,sub(get(p+7*i),base));
        straight=dot(e,e)<1e-18;
    }
    if (straight && n>2) {
        V side=cross(axis,__builtin_fabs(axis.x)<.8*p[10]?V3(1,0,0):V3(0,1,0));
        V offset=mul(side,.15*reach/root(dot(side,side)));
        double *mid=p+7*(n/2)+4;
        put(mid,add(get(mid),offset));
    }
    for (I k=0;k<iterations;k++) {
        put(p+7*(n-1)+4,target);
        for (I i=n-1;i>0;i--) {
            double *q=p+7*i;
            put(q-3,aimed(get(q+4),get(q-3),q[3]));
        }
        put(p+4,base);
        for (I i=1;i<n;i++) {
            double *q=p+7*i;
            put(q+4,aimed(get(q-3),get(q+4),q[3]));
        }
        V e=sub(target,get(p+7*(n-1)+4));
        if (dot(e,e)<1e-16) break;
    }
    return 1;
}

/* One subdivision level for an indexed quad mesh. Buffer layout in
   doubles: 3N positions, 4M indices, 3(N+5M) output coordinates, 16M
   output indices, 5N vertex statistics, 8M hash slots, 12M edge records.
   Edge records store the oriented endpoints and incidence count. */
static uint32_t edge_hash(uint32_t a,uint32_t b) {
    uint32_t h=a*0x9e3779b1u+b*0x85ebca77u;
    h^=h>>16;
    return h;
}
I hs3_subdiv(I addr,I words,I n,I m,I curved) {
    if (!addr || (addr&7) || n<4 || n>1000000 || m<1 || m>500000 ||
        words<11*n+55*m || (curved!=0 && curved!=1)) return 0;
    double *p=(double *)(uintptr_t)addr,*faces=p+3*n,*out=faces+4*m;
    double *quads=out+3*(n+5*m),*stats=quads+16*m,*slots=stats+5*n,*edges=slots+8*m;
    if (!valid(p,(int)(3*n))) return 0;
    for (I i=0;i<5*n+8*m;i++) stats[i]=0;
    for (I i=0;i<3*n;i++) out[i]=0;
    I ne=0;
    for (I f=0;f<m;f++) {
        I v[4],e[4];
        V center=V3(0,0,0);
        for (int k=0;k<4;k++) {
            double id=faces[4*f+k];
            if (!index_ok(id,n)) return 0;
            v[k]=(I)id;
            for (int j=0;j<k;j++) if (v[j]==v[k]) return 0;
            center=add(center,get(p+3*v[k]));
        }
        center=mul(center,.25);
        put(out+3*(n+f),center);
        for (int k=0;k<4;k++) {
            I a=v[k],b=v[(k+1)&3],lo=a<b?a:b,hi=a<b?b:a;
            I slot=edge_hash((uint32_t)lo,(uint32_t)hi)%(uint32_t)(8*m);
            while (slots[slot]!=0) {
                double *edge=edges+3*((I)slots[slot]-1);
                if ((edge[0]==a && edge[1]==b) || (edge[0]==b && edge[1]==a)) break;
                if (++slot==8*m) slot=0;
            }
            if (slots[slot]==0) {
                double *edge=edges+3*ne;
                edge[0]=a;edge[1]=b;edge[2]=0;
                slots[slot]=(double)++ne;
                put(out+3*(n+m+ne-1),add(get(p+3*a),get(p+3*b)));
            }
            I id=(I)slots[slot]-1;
            if (++edges[3*id+2]>2) return 0;
            e[k]=n+m+id;
            double *mid=out+3*e[k];
            put(mid,add(get(mid),center));
            double *r=out+3*a;
            V adjacent=mul(add(get(p+3*b),get(p+3*v[(k+3)&3])),.5);
            put(r,add(get(r),add(center,add(get(p+3*a),adjacent))));
            stats[5*a]+=1;
        }
        for (int k=0;k<4;k++) {
            double *face=quads+16*f+4*k;
            face[0]=v[k];face[1]=e[k];face[2]=n+f;face[3]=e[(k+3)&3];
        }
    }
    for (I i=0;i<ne;i++) {
        const double *edge=edges+3*i;
        I a=(I)edge[0],b=(I)edge[1];
        double *mid=out+3*(n+m+i);
        if (!curved || edge[2]==1) put(mid,mul(add(get(p+3*a),get(p+3*b)),.5));
        else put(mid,mul(get(mid),.25));
        if (edge[2]==1) {
            double *s=stats+5*a,*t=stats+5*b;
            s[1]++; t[1]++;
            put(s+2,add(get(s+2),get(p+3*b)));
            put(t+2,add(get(t+2),get(p+3*a)));
        }
    }
    for (I i=0;i<n;i++) {
        double *s=stats+5*i,*r=out+3*i;
        V x=get(p+3*i);
        double degree=s[0];
        if (!curved || degree==0) put(r,x);
        else if (s[1]==2) put(r,mul(add(mul(x,6),get(s+2)),.125));
        else if (s[1]!=0 || degree<3) put(r,x);
        else put(r,mul(add(mul(get(r),1/degree),mul(x,degree-3)),1/degree));
    }
    return n+m+ne;
}
