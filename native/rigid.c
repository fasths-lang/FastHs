/* FastHs 3D. Single-owner region storage, no heap allocation during simulation.
   All public arguments use the FastHs Int ABI. The caller owns the aligned arena
   and the 20-double transfer records described in Physics.Rigid. */
#include <stdint.h>
#include <stddef.h>

typedef int64_t I;
typedef struct { double x,y,z; } V;
typedef struct { V v; double w; } Q;
typedef struct {
    V p, h, v, spin, invI;
    Q q;
    double mass, im, mu, bounce;
    int box,disabled;
    V axis[3], lo, hi;
} Body;
typedef struct {
    V ra, rb;
    double invN, invU, invV, impulse, frictionU, frictionV, target;
} Point;
typedef struct {
    int a,b,count,axial;
    V n,u,v;
    double depth,mu;
    Point pts[4];
} Pair;
typedef struct { int a,b; V la,lb; double rest; } Joint;
typedef struct {
    int cap, count, contacts, candidates, links, impacts;
    /* Followed by bodies, a rollback buffer, pairs, joints and sort order. */
    Body bodies[];
} World;

#define MAX_BODIES 16384
#define WORLD(x) ((World *)(uintptr_t)(x))
#define EX(x) ((double *)(uintptr_t)(x))
#define V3(a,b,c) ((V){(a),(b),(c)})
static inline double absd(double a) { return __builtin_fabs(a); }
/* Match FastHs sqrt without adding an errno-setting libm dependency. */
#if defined(__clang__) && !defined(__wasm__)
extern double root(double) __asm__("llvm.sqrt.f64");
#else
static inline double root(double a) { return __builtin_sqrt(a); }
#endif
static inline double min2(double a,double b) { return a < b ? a : b; }
static inline double max2(double a,double b) { return a > b ? a : b; }
static inline double clamp(double x,double lo,double hi) { return min2(hi,max2(lo,x)); }
static inline double lane(V a,int i) { return i == 0 ? a.x : i == 1 ? a.y : a.z; }
static inline V add(V a,V b) { return V3(a.x+b.x,a.y+b.y,a.z+b.z); }
static inline V sub(V a,V b) { return V3(a.x-b.x,a.y-b.y,a.z-b.z); }
static inline V mul(V a,double s) { return V3(a.x*s,a.y*s,a.z*s); }
static inline V mag(V a) { return V3(absd(a.x),absd(a.y),absd(a.z)); }
static inline double dot(V a,V b) { return a.x*b.x+a.y*b.y+a.z*b.z; }
static inline V cross(V a,V b) {
    return V3(a.y*b.z-a.z*b.y,a.z*b.x-a.x*b.z,a.x*b.y-a.y*b.x);
}
static inline V read3(const double *p) { return V3(p[0],p[1],p[2]); }
static inline void write3(double *p,V a) { p[0]=a.x; p[1]=a.y; p[2]=a.z; }
static inline double len2(V a) { return dot(a,a); }
static inline V unit(V a) { return mul(a,1/root(len2(a))); }
static inline void normalize(Q *q) {
    double s=1/root(len2(q->v)+q->w*q->w);
    q->w*=s;
    q->v=mul(q->v,s);
}

static void update_bounds(Body *b) {
    V extent=b->h;
    if (b->box) {
        double x=b->q.v.x,y=b->q.v.y,z=b->q.v.z,w=b->q.w;
        b->axis[0]=V3(1-2*(y*y+z*z),2*(x*y+z*w),2*(x*z-y*w));
        b->axis[1]=V3(2*(x*y-z*w),1-2*(x*x+z*z),2*(y*z+x*w));
        b->axis[2]=V3(2*(x*z+y*w),2*(y*z-x*w),1-2*(x*x+y*y));
        extent=add(add(mul(mag(b->axis[0]),b->h.x),mul(mag(b->axis[1]),b->h.y)),
                   mul(mag(b->axis[2]),b->h.z));
    }
    b->lo=sub(b->p,extent);
    b->hi=add(b->p,extent);
}

static inline int max_pairs(int n) { return 8*n+16; }
static inline Pair *pairs(World *w) { return (Pair *)(w->bodies+2*w->cap); }
static inline Joint *joints(World *w) { return (Joint *)(pairs(w)+max_pairs(w->cap)); }
static inline int *order(World *w) { return (int *)(joints(w)+2*w->cap); }

I hs3_size(I cap) {
    if (cap<1 || cap>MAX_BODIES) return 0;
    return (I)sizeof(World)+cap*(I)(2*sizeof(Body)+2*sizeof(Joint)+sizeof(int))+
           (I)max_pairs((int)cap)*(I)sizeof(Pair);
}

I hs3_init(I addr,I bytes,I cap) {
    I needed=hs3_size(cap);
    if (!addr || (addr&7) || !needed || bytes<needed) return 0;
    World *w=WORLD(addr);
    w->cap=(int)cap;
    w->count=w->contacts=w->candidates=w->links=w->impacts=0;
    return 1;
}

/* Record = shape, position XYZ, half extents XYZ, quaternion XYZW,
   linear velocity XYZ, angular velocity XYZ, mass, friction, restitution.
   Mass zero means static. The only valid new index is the current length. */
I hs3_put(I addr,I index,I source) {
    if (!addr || !source || ((addr|source)&7)) return 0;
    World *w=WORLD(addr);
    if (index<0 || index>w->count || index>=w->cap) return 0;
    const double *r=EX(source);
    for (int i=0;i<20;i++) if (!(absd(r[i])<=1e6)) return 0;
    if ((r[0]!=0 && r[0]!=1) || r[4]<.0001 || r[5]<.0001 || r[6]<.0001 ||
        (r[0]==0 && (r[4]!=r[5] || r[4]!=r[6])) ||
        (r[17]!=0 && r[17]<.0001) || r[18]<0 || r[18]>4 || r[19]<0 || r[19]>1) return 0;
    Q q={read3(r+7),r[10]};
    if (len2(q.v)+q.w*q.w<1e-16) return 0;
    normalize(&q);
    Body *b=w->bodies+index;
    b->q=q; b->box=(int)r[0]; b->p=read3(r+1); b->h=read3(r+4);
    b->mass=r[17]; b->im=r[17]>0 ? 1/r[17] : 0; b->disabled=0;
    b->v=b->im ? read3(r+11) : V3(0,0,0);
    b->spin=b->im ? read3(r+14) : V3(0,0,0);
    b->mu=r[18]; b->bounce=r[19];
    double x=r[4]*r[4],y=r[5]*r[5],z=r[6]*r[6];
    double k=b->im*2.5/x;
    b->invI=b->box ? V3(3*b->im/(y+z),3*b->im/(x+z),3*b->im/(x+y)) : V3(k,k,k);
    update_bounds(b);
    if (index==w->count) { order(w)[index]=(int)index; w->count++; }
    w->contacts=w->candidates=w->impacts=0;
    return 1;
}

I hs3_read(I addr,I start,I count,I dest) {
    if (!addr || !dest || ((addr|dest)&7)) return 0;
    World *w=WORLD(addr);
    if (start<0 || start>w->count || count<0 || count>w->count-start) return 0;
    double *r=EX(dest);
    for (I i=0;i<count;i++,r+=20) {
        const Body *b=w->bodies+start+i;
        r[0]=b->box; write3(r+1,b->p); write3(r+4,b->h);
        write3(r+7,b->q.v); r[10]=b->q.w;
        write3(r+11,b->v); write3(r+14,b->spin);
        r[17]=b->mass; r[18]=b->mu; r[19]=b->bounce;
    }
    return 1;
}

static inline V inertia(const Body *b,V x) {
    /* A scalar inverse inertia commutes with every rotation. */
#ifdef HS3_REFERENCE_CONTACTS
    if (!b->box) return mul(x,b->invI.x);
#else
    if (b->invI.x==b->invI.y && b->invI.y==b->invI.z) return mul(x,b->invI.x);
#endif
    return add(add(mul(b->axis[0],b->invI.x*dot(x,b->axis[0])),
                   mul(b->axis[1],b->invI.y*dot(x,b->axis[1]))),
                   mul(b->axis[2],b->invI.z*dot(x,b->axis[2])));
}
/* Apply a world-space impulse at a world-space point. The six input words
   are position XYZ then impulse XYZ. Keep the last solved contacts readable
   until a pose is replaced or another step begins. */
I hs3_impulse(I addr,I index,I source) {
    if (!addr || !source || ((addr|source)&7)) return 0;
    World *w=WORLD(addr);
    if (index<0 || index>=w->count) return 0;
    Body *b=w->bodies+index;
    if (!b->im) return 0;
    const double *r=EX(source);
    for (int i=0;i<6;i++) if (!(absd(r[i])<=1e6)) return 0;
    V arm=sub(read3(r),b->p),j=read3(r+3);
    V v=add(b->v,mul(j,b->im)),spin=add(b->spin,inertia(b,cross(arm,j)));
    if (!(len2(v)<=1e16 && len2(spin)<=1e16)) return 0;
    b->v=v; b->spin=spin;
    return 1;
}

/* One record per interacting pair. The normal points from a to b.
   Depth is measured before positional correction. Impulses are in N s. */
I hs3_contact(I addr,I index,I dest) {
    if (!addr || !dest || ((addr|dest)&7)) return 0;
    const World *w=WORLD(addr);
    if (index<0 || index>=w->contacts) return 0;
    const Pair *m=pairs(WORLD(addr))+index;
    double *r=EX(dest),total=0;
    r[0]=m->a; r[1]=m->b;
    write3(r+2,m->n); r[5]=m->depth;
    for (int i=0;i<m->count;i++) total+=m->pts[i].impulse;
    r[6]=total;
    return 1;
}
static inline V velocity(const Body *a,const Body *b,V ra,V rb) {
    return add(sub(b->v,a->v),sub(cross(b->spin,rb),cross(a->spin,ra)));
}
static inline double effective(const Body *a,const Body *b,V ra,V rb,V d) {
    V x=cross(ra,d),y=cross(rb,d);
    return 1/(a->im+b->im+dot(x,inertia(a,x))+dot(y,inertia(b,y)));
}
static inline void impulse(Body *a,Body *b,V ra,V rb,V j) {
    if (a->im) {
        a->v=sub(a->v,mul(j,a->im));
        a->spin=sub(a->spin,inertia(a,cross(ra,j)));
    }
    if (b->im) {
        b->v=add(b->v,mul(j,b->im));
        b->spin=add(b->spin,inertia(b,cross(rb,j)));
    }
}

/* Local anchors and rest length in metres. A zero rest length is a
   ball socket. Two sockets on one axis leave the hinge rotation free. */
I hs3_joint(I addr,I index,I src) {
    if (!addr || !src || ((addr|src)&7)) return 0;
    World *w=WORLD(addr);
    if (index<0 || index>w->links || index>=2*w->cap) return 0;
    const double *p=EX(src);
    for (int i=0;i<9;i++) if (!(absd(p[i])<=1e6)) return 0;
    I a=(I)p[0],b=(I)p[1];
    if (a<0 || b<0 || a>=w->count || b>=w->count || a==b ||
        a!=p[0] || b!=p[1] || p[8]<0) return 0;
    joints(w)[index]=(Joint){(int)a,(int)b,read3(p+2),read3(p+5),p[8]};
    if (index==w->links) w->links++;
    return 1;
}
I hs3_clear_joints(I addr) {
    if (!addr || (addr&7)) return 0;
    WORLD(addr)->links=0;
    return 1;
}
static inline V arm_world(Q q,V r) {
    return add(r,mul(cross(q.v,add(cross(q.v,r),mul(r,q.w))),2));
}
static void constrain(Body *b,const Joint *j,double dt,int position) {
    Body *a=b+j->a,*other=b+j->b;
    double im=a->im+other->im;
    if (!im) return;
    V ra=arm_world(a->q,j->la),rb=arm_world(other->q,j->lb);
    V delta=sub(add(other->p,rb),add(a->p,ra));
    if (position) delta=add(delta,sub(other->lo,a->lo));
    double len=root(len2(delta));
    V n=len>1e-12 ? mul(delta,1/len) : V3(1,0,0);
    V error=j->rest ? mul(n,len-j->rest) : delta;
    if (position) {
        V correction=mul(error,1/im);
        a->lo=add(a->lo,mul(correction,a->im));
        other->lo=sub(other->lo,mul(correction,other->im));
        return;
    }
    for (int k=0;k<(j->rest ? 1 : 3);k++) {
        V axis=j->rest ? n : V3(k==0,k==1,k==2);
        double speed=dot(axis,velocity(a,other,ra,rb));
        double bias=.2*dot(axis,error)/dt;
        double lambda=-(speed+bias)*effective(a,other,ra,rb,axis);
        impulse(a,other,ra,rb,mul(axis,lambda));
    }
}

static inline double radius(const Body *b,V n) {
    return b->h.x*absd(dot(b->axis[0],n))+b->h.y*absd(dot(b->axis[1],n))+
           b->h.z*absd(dot(b->axis[2],n));
}
static V support(const Body *a,V n) {
    V p=a->p;
    for (int i=0;i<3;i++) {
        double d=dot(n,a->axis[i]);
        if (absd(d)>1e-9) p=add(p,mul(a->axis[i],d>0?lane(a->h,i):-lane(a->h,i)));
    }
    return p;
}
static void single(Pair *m,V n,double depth,V p) {
    m->n=n; m->depth=depth; m->count=1; m->pts[0].ra=p;
}

static int sphere_box(const Body *a,const Body *b,Pair *m) {
    V rel=sub(a->p,b->p),p=b->p,out=b->axis[0];
    double gap=1e30;
    for (int k=0;k<3;k++) {
        double x=dot(rel,b->axis[k]),h=lane(b->h,k);
        p=add(p,mul(b->axis[k],clamp(x,-h,h)));
        if (h-absd(x)<gap) { gap=h-absd(x); out=mul(b->axis[k],x<0?-1:1); }
    }
    V d=sub(p,a->p);
    double l2=len2(d),r=a->h.x;
    if (l2>r*r) return 0;
    if (l2>1e-20) {
        double l=root(l2);
        single(m,mul(d,1/l),r-l,p);
    } else single(m,mul(out,-1),r+gap,add(a->p,mul(out,gap)));
    return 1;
}

/* Clip one convex incident quad by the four sides of the reference face.
   Each plane adds at most one vertex. Bound the output explicitly as well. */
static int clip_face(const V *in,int n,V *out,V dir,double dist) {
    if (!n) return 0;
    V a=in[n-1];
    double da=dot(dir,a)-dist;
    int j=0;
    for (int i=0;i<n;i++) {
        V b=in[i];
        double db=dot(dir,b)-dist;
        if ((da>0)!=(db>0) && j<8) out[j++]=add(a,mul(sub(b,a),da/(da-db)));
        if (db<=0 && j<8) out[j++]=b;
        a=b; da=db;
    }
    return j;
}
static void face_points(const Body *ref,const Body *inc,int face,V n,Pair *m) {
    int k=0;
    for (int i=1;i<3;i++)
        if (absd(dot(inc->axis[i],n))>absd(dot(inc->axis[k],n))) k=i;
    int i=(k+1)%3,j=(k+2)%3;
    V center=add(sub(inc->p,ref->p),mul(inc->axis[k],
                    dot(inc->axis[k],n)>0?-lane(inc->h,k):lane(inc->h,k)));
    V u=mul(inc->axis[i],lane(inc->h,i)),v=mul(inc->axis[j],lane(inc->h,j));
    V p[8],t[8];
    p[0]=sub(sub(center,u),v); p[1]=sub(add(center,u),v);
    p[2]=add(add(center,u),v); p[3]=add(sub(center,u),v);
    int cnt=4;
    for (int l=0;l<3;l++) if (l!=face) {
        double h=lane(ref->h,l);
        cnt=clip_face(p,cnt,t,ref->axis[l],h);
        cnt=clip_face(t,cnt,p,mul(ref->axis[l],-1),h);
    }
    /* Select the deepest contact followed by points farthest from the set. */
    int keep=0;
    for (int l=0;l<cnt;l++) {
        double d=lane(ref->h,face)-dot(n,p[l]);
        if (d>=-1e-7) p[keep++]=add(p[l],mul(n,.5*d));
    }
    while (keep && m->count<4) {
        double best=-1e40;
        int index=0;
        for (int l=0;l<keep;l++) {
            double s=m->count ? 1e40 : -dot(p[l],n);
            for (int q=0;q<m->count;q++) s=min2(s,len2(sub(p[l],m->pts[q].ra)));
            if (s>best) { best=s; index=l; }
        }
        if (m->count && best<1e-18) break;
        m->pts[m->count++].ra=p[index];
        p[index]=p[--keep];
    }
    for (int l=0;l<m->count;l++) m->pts[l].ra=add(ref->p,m->pts[l].ra);
}

static int boxes(const Body *a,const Body *b,Pair *m) {
    V d=sub(b->p,a->p),n=V3(0,1,0);
    double depth=1e40;
    int best=0;
    for (int k=0;k<15;k++) {
        V ax;
        if (k<3) ax=a->axis[k];
        else if (k<6) ax=b->axis[k-3];
        else {
            ax=cross(a->axis[(k-6)/3],b->axis[k%3]);
            if (len2(ax)<1e-12) continue;
            ax=unit(ax);
        }
        double t=dot(d,ax);
        double overlap=radius(a,ax)+radius(b,ax)-absd(t);
        if (overlap<0) return 0;
        if (overlap+(k>=6?1e-5:0)<depth) {
            n=mul(ax,t<0?-1:1); best=k; depth=overlap;
        }
    }
    m->n=n; m->depth=depth; m->count=0;
    if (best<3) face_points(a,b,best,n,m);
    else if (best<6) face_points(b,a,best-3,mul(n,-1),m);
    if (!m->count) {
        V x=support(a,n),y=support(b,mul(n,-1));
        if (best>=6) {
            int i=(best-6)/3,j=best%3;
            V u=a->axis[i],v=b->axis[j],r=sub(y,x);
            double c=dot(u,v),den=1-c*c;
            if (den>1e-12) {
                double s=clamp((dot(r,u)-c*dot(r,v))/den,-lane(a->h,i),lane(a->h,i));
                double t=clamp(c*s-dot(r,v),-lane(b->h,j),lane(b->h,j));
                s=clamp(dot(r,u)+c*t,-lane(a->h,i),lane(a->h,i));
                x=add(x,mul(u,s)); y=add(y,mul(v,t));
            }
        }
        single(m,n,depth,mul(add(x,y),.5));
    }
    return 1;
}

static int collide(const Body *a,const Body *b,Pair *m) {
    if (a->box && b->box) return boxes(a,b,m);
    if (b->box) return sphere_box(a,b,m);
    if (a->box) {
        if (!sphere_box(b,a,m)) return 0;
        m->n=mul(m->n,-1);
        return 1;
    }
    V d=sub(b->p,a->p);
    double rr=a->h.x+b->h.x,l2=len2(d);
    if (l2>rr*rr) return 0;
    double len=root(l2);
    V n=len>1e-10 ? mul(d,1/len) : V3(1,0,0);
    single(m,n,rr-len,add(a->p,mul(n,.5*(a->h.x-b->h.x+len))));
    return 1;
}

static void prepare(const Body *a,const Body *b,Pair *m) {
    V n=m->n;
    /* A centred, face-on load on parallel surfaces has zero torque. Resolve
       its resultant at the centroid instead of alternating the four corners.
       Never collapse a partial support, a glancing hit or a spinning body. */
    m->axial=0;
    if (m->count==4 && len2(a->spin)+len2(b->spin)<1e-24 &&
        len2(cross(n,sub(a->v,b->v)))<1e-24) {
        V c=mul(add(add(m->pts[0].ra,m->pts[2].ra),add(m->pts[1].ra,m->pts[3].ra)),.25);
        int flat=1;
        for (int i=0;i<4;i++)
            if (absd(dot(n,sub(m->pts[i].ra,c)))>1e-10) flat=0;
        if (flat && (!a->im || len2(cross(n,sub(c,a->p)))<1e-20) &&
                    (!b->im || len2(cross(n,sub(c,b->p)))<1e-20)) {
            m->count=1;
            m->pts[0].ra=c;
            m->axial=1;
        }
    }
    m->u=unit(absd(n.x)<.8 ? V3(0,n.z,-n.y) : V3(-n.z,0,n.x));
    m->v=cross(n,m->u);
    m->mu=root(a->mu*b->mu);
    for (int k=0;k<m->count;k++) {
        Point *p=&m->pts[k];
        V anchor=p->ra;
        p->ra=sub(anchor,a->p);
        p->rb=sub(anchor,b->p);
        p->invN=effective(a,b,p->ra,p->rb,n);
        p->invU=effective(a,b,p->ra,p->rb,m->u);
        p->invV=effective(a,b,p->ra,p->rb,m->v);
        double speed=dot(n,velocity(a,b,p->ra,p->rb));
        p->target=speed<-.5 ? -speed*max2(a->bounce,b->bounce) : 0;
        p->impulse=p->frictionU=p->frictionV=0;
    }
}
static inline V friction(Point *p,const Pair *m,V d,double j) {
    double u=p->frictionU-dot(d,m->u)*p->invU;
    double v=p->frictionV-dot(d,m->v)*p->invV;
    double r=u*u+v*v,limit=m->mu*j;
    if (r>limit*limit) {
        double s=limit/root(r);
        u*=s; v*=s;
    }
    V t=add(mul(m->u,u-p->frictionU),mul(m->v,v-p->frictionV));
    p->frictionU=u; p->frictionV=v;
    return t;
}
#ifndef HS3_REFERENCE_CONTACTS
/* The fixed side contributes no velocity, inverse mass or spin. The sign
   converts motion of the dynamic body to the stored b-minus-a convention. */
static inline void solve_fixed(Body *b,Pair *m,int sign) {
    V v=mul(b->v,sign),spin=mul(b->spin,sign);
    for (int k=0;k<m->count;k++) {
        Point *p=m->pts+k;
        V arm=sign>0?p->rb:p->ra;
        V d=add(v,cross(spin,arm));
        double old=p->impulse;
        double j=max2(0,old+(p->target-dot(d,m->n))*p->invN);
        if (j==0 && old==0) continue;
        p->impulse=j;
        if (j!=old) {
            V impulseN=mul(m->n,j-old);
            v=add(v,mul(impulseN,b->im));
            spin=add(spin,inertia(b,cross(arm,impulseN)));
            d=add(v,cross(spin,arm));
        }
        if (m->mu==0) continue;
        V t=friction(p,m,d,j);
        v=add(v,mul(t,b->im));
        spin=add(spin,inertia(b,cross(arm,t)));
    }
    b->v=mul(v,sign);
    b->spin=mul(spin,sign);
}
#endif
static void solve(Body *a,Body *b,Pair *m) {
    if (m->axial && len2(a->spin)+len2(b->spin)<1e-24 &&
        len2(cross(m->n,sub(b->v,a->v)))<1e-24) {
        Point *p=m->pts;
        double old=p->impulse;
        double j=max2(0,old+(p->target-dot(sub(b->v,a->v),m->n))*p->invN);
        p->impulse=j;
        a->v=sub(a->v,mul(m->n,(j-old)*a->im));
        b->v=add(b->v,mul(m->n,(j-old)*b->im));
        return;
    }
#ifndef HS3_REFERENCE_CONTACTS
    if (!a->im) { solve_fixed(b,m,1); return; }
    if (!b->im) { solve_fixed(a,m,-1); return; }
#endif
    for (int k=0;k<m->count;k++) {
        Point *p=&m->pts[k];
        V d=velocity(a,b,p->ra,p->rb);
        double old=p->impulse;
        double j=max2(0,old+(p->target-dot(d,m->n))*p->invN);
        if (j==0 && old==0) continue;
        p->impulse=j;
        impulse(a,b,p->ra,p->rb,mul(m->n,j-old));
        if (m->mu==0) continue;
        d=velocity(a,b,p->ra,p->rb);
        V t=friction(p,m,d,j);
        impulse(a,b,p->ra,p->rb,t);
    }
}

/* Select the longest axis, then exploit coherence in its previous order. */
static int broad(World *w,Body *b,int axis) {
    int *ids=order(w);
    int count=0,candidates=0;
    for (int i=1;i<w->count;i++) {
        int id=ids[i],j=i;
        double x=lane(b[id].lo,axis);
        while (j>0 && lane(b[ids[j-1]].lo,axis)>x) {
            ids[j]=ids[j-1]; j--;
        }
        ids[j]=id;
    }
    Pair *contacts=pairs(w);
    for (int i=0;i<w->count;i++) {
        int ia=ids[i];
        const Body *a=b+ia;
        if (a->disabled) continue;
        double upper=lane(a->hi,axis);
        for (int j=i+1;j<w->count;j++) {
            int ib=ids[j];
            const Body *other=b+ib;
            if (lane(other->lo,axis)>upper) break;
            if (other->disabled || (!a->im && !other->im) ||
                a->lo.y>other->hi.y || other->lo.y>a->hi.y ||
                a->lo.z>other->hi.z || other->lo.z>a->hi.z ||
                a->lo.x>other->hi.x || other->lo.x>a->hi.x) continue;
            candidates++;
            /* The final slot is scratch for testing a possible overflow. */
            Pair *m=contacts+count;
            if (!collide(a,other,m)) continue;
            if (count==max_pairs(w->cap)-1) return -1;
            m->a=ia; m->b=ib;
            prepare(a,other,m);
            count++;
        }
    }
    w->candidates=candidates;
    w->contacts=count;
    return count;
}

/* Translational continuous collision. Each TOI is evaluated against the
   actual rounded box (including edge and vertex features), not its AABB. */
enum { MAX_HITS=32 };
typedef struct { int a,b; double time,total; V n,arm; } Hit;

static int enter_ball(V r,V v,double radius0,double span,double *time) {
    double a=len2(v),b=dot(r,v),c=len2(r)-radius0*radius0;
    if (b>=0 || a==0) return 0;
    double t=0;
    if (c>0) {
        double disc=b*b-a*c;
        if (disc<0) return 0;
        t=c/(-b+root(disc));
    }
    if (t>span) return 0;
    *time=t;
    return 1;
}
static int sweep_round(const Body *a,const Body *b,Hit *hit) {
    V r=sub(a->p,b->p),v=sub(a->v,b->v);
    if (!b->box) {
        double t;
        if (!enter_ball(r,v,a->h.x+b->h.x,hit->time,&t)) return 0;
        V p=add(r,mul(v,t));
        if (len2(p)<1e-24) return 0;
        V n=mul(unit(p),-1);
        if (dot(n,v)<=1e-9) return 0;
        hit->n=n; hit->arm=mul(n,a->h.x); hit->time=t;
        return 1;
    }
    /* Between successive slab crossings the active coordinates of the
       closest point are fixed. The squared distance is quadratic there. */
    double ts[8]={0,hit->time},x[3],d[3];
    int count=2;
    for (int k=0;k<3;k++) {
        x[k]=dot(r,b->axis[k]); d[k]=dot(v,b->axis[k]);
        if (!d[k]) continue;
        for (int sign=-1;sign<=1;sign+=2) {
            double t=(sign*lane(b->h,k)-x[k])/d[k];
            if (t<=0 || t>=hit->time) continue;
            int i=count++;
            while (i && ts[i-1]>t) { ts[i]=ts[i-1]; i--; }
            ts[i]=t;
        }
    }
    for (int i=1;i<count;i++) {
        double lo=ts[i-1],hi=ts[i];
        if (hi<=lo) continue;
        V q=V3(0,0,0),u=q;
        for (int k=0;k<3;k++) {
            double mid=x[k]+d[k]*.5*(lo+hi),h=lane(b->h,k);
            if (absd(mid)<=h) continue;
            q=add(q,mul(b->axis[k],x[k]+d[k]*lo-(mid>0?h:-h)));
            u=add(u,mul(b->axis[k],d[k]));
        }
        double t;
        if (!enter_ball(q,u,a->h.x,hi-lo,&t)) continue;
        V p=add(q,mul(u,t));
        if (len2(p)<1e-24) continue;
        V n=mul(unit(p),-1);
        if (dot(n,v)<=1e-9) continue;
        hit->n=n; hit->arm=mul(n,a->h.x); hit->time=lo+t;
        return 1;
    }
    return 0;
}
static int sweep_boxes(const Body *a,const Body *b,Hit *hit) {
    V r=sub(b->p,a->p),v=sub(b->v,a->v),n=V3(0,0,0);
    double enter=-1e30,leave=hit->time;
    for (int k=0;k<15;k++) {
        V axis=k<3?a->axis[k]:k<6?b->axis[k-3]:cross(a->axis[(k-6)/3],b->axis[(k-6)%3]);
        if (k>=6) {
            if (len2(axis)<1e-20) continue;
            axis=unit(axis);
        }
        double h=radius(a,axis)+radius(b,axis),x=dot(r,axis),s=dot(v,axis);
        if (absd(s)<1e-12) { if (absd(x)>h) return 0; continue; }
        double t0=(-h-x)/s,t1=(h-x)/s;
        if (min2(t0,t1)>enter) {
            enter=min2(t0,t1); n=mul(axis,s<0?1:-1);
        }
        leave=min2(leave,max2(t0,t1));
        if (leave<enter || leave<0) return 0;
    }
    if (enter < -1e-10 || dot(n,v)>=-1e-9) return 0;
    hit->time=max2(enter,0); hit->n=n;
    V delta=add(r,mul(v,hit->time));
    /* Use the smaller support's projected centre for a face-on impact.
       An overlapping manifold is handled by the discrete solver below. */
    V supportA=sub(support(a,n),a->p);
    V supportB=add(delta,sub(support(b,mul(n,-1)),b->p));
    hit->arm=len2(a->h)<=len2(b->h)?supportA:supportB;
    return 1;
}
/* Integrate a constant world-space angular velocity along the arc. Reduce
   the half angle before the polynomial, then square back to the full turn.
   Keeping this freestanding also keeps the wasm and native paths identical. */
static void spin_pose(Body *b,double t) {
    V v=mul(b->spin,t*.5);
    double x=len2(v);
    if (x==0 || !(x<=1e28)) return;
    int k=0;
    while (x>.015625) { x*=.25; v=mul(v,.5); k++; }
    double s=1+x*(-1./6+x*(1./120+x*(-1./5040+x/362880)));
    double c=1+x*(-.5+x*(1./24+x*(-1./720+x*(1./40320-x/3628800))));
    Q r={mul(v,s),c};
    while (k-->0) {
        double w=r.w*r.w-len2(r.v);
        r.v=mul(r.v,2*r.w); r.w=w;
        normalize(&r);
    }
    Q q=b->q;
    b->q.v=add(add(mul(q.v,r.w),mul(r.v,q.w)),cross(r.v,q.v));
    b->q.w=r.w*q.w-dot(r.v,q.v);
    normalize(&b->q);
}
static double spin_speed(const Body *b) {
    return b->box?root(len2(b->spin)*len2(b->h)):0;
}
static double separating_gap(const Body *a,const Body *b,V *normal) {
    V d=sub(b->p,a->p);
    if (!a->box) {
        V closest=d;
        for (int i=0;i<3;i++) {
            double h=lane(b->h,i);
            closest=sub(closest,mul(b->axis[i],clamp(dot(d,b->axis[i]),-h,h)));
        }
        double l=root(len2(closest));
        *normal=l>1e-14?mul(closest,1/l):b->axis[0];
        return l-a->h.x;
    }
    double gap=-1e40;
    for (int k=0;k<15;k++) {
        V n=k<3?a->axis[k]:k<6?b->axis[k-3]:cross(a->axis[(k-6)/3],b->axis[k%3]);
        if (k>=6) { if (len2(n)<1e-18) continue; n=unit(n); }
        double x=dot(d,n),g=absd(x)-radius(a,n)-radius(b,n);
        if (g>gap) { gap=g; *normal=x<0?mul(n,-1):n; }
    }
    return gap;
}
/* The separating plane stays fixed for each individual advance. Relative
   linear closing speed plus both angular tip speeds bounds its motion. */
static int sweep_rotating(const Body *a,const Body *b,double angular,Hit *h) {
    double t=0;
    for (int iteration=0;iteration<160;iteration++) {
        Body x=*a,y=*b;
        x.p=add(x.p,mul(x.v,t)); y.p=add(y.p,mul(y.v,t));
        spin_pose(&x,t); spin_pose(&y,t);
        update_bounds(&x); update_bounds(&y);
        V n=V3(1,0,0);
        double gap=separating_gap(&x,&y,&n);
        if (gap<=1e-8) {
            V arm=mul(n,x.h.x);
            if (x.box) {
                Pair manifold={0};
                /* Move only the witness query inside the numerical skin. */
                Body probe=y;
                probe.p=sub(probe.p,mul(n,2e-8));
                if (!boxes(&x,&probe,&manifold)) return -3;
                double fastest=1e40;
                for (int i=0;i<manifold.count;i++) {
                    V p=manifold.pts[i].ra,ra=sub(p,x.p),rb=sub(p,y.p);
                    double v=dot(n,velocity(&x,&y,ra,rb));
                    if (v<fastest) { fastest=v; arm=ra; }
                }
            }
            V rb=sub(add(x.p,arm),y.p);
            if (dot(n,velocity(&x,&y,arm,rb))>=-1e-8) return 0;
            h->n=n; h->arm=arm; h->time=t;
            return 1;
        }
        double speed=dot(n,sub(a->v,b->v))+angular;
        if (speed<=0 || gap>speed*(h->time-t)) return 0;
        t+=gap/speed;
    }
    return -3;
}

static int sweep(Body *b,int count,double dt,Hit *hits) {
    int nh=0;
    while (dt>0) {
        Hit h={.a=-1,.time=dt};
        for (int i=0;i<count;i++) for (int j=i+1;j<count;j++) {
            int ia=(b[i].box && !b[j].box)?j:i,ib=ia==i?j:i;
            Body *a=b+ia,*other=b+ib;
            if (a->disabled || other->disabled || (!a->im && !other->im)) continue;
            V motion=mul(sub(a->v,other->v),h.time);
            V gap=sub(other->lo,a->hi),back=sub(a->lo,other->hi);
            double angular=spin_speed(a)+spin_speed(other);
            if (angular>0) {
                double pad=angular*h.time;
                V v=V3(pad,pad,pad);
                gap=sub(gap,v); back=sub(back,v);
            }
            if (gap.x>max2(motion.x,0) || back.x>max2(-motion.x,0) ||
                gap.y>max2(motion.y,0) || back.y>max2(-motion.y,0) ||
                gap.z>max2(motion.z,0) || back.z>max2(-motion.z,0)) continue;
            Hit candidate={.time=h.time};
            int found=angular>0?sweep_rotating(a,other,angular,&candidate):
                (a->box?sweep_boxes(a,other,&candidate):sweep_round(a,other,&candidate));
            if (found<0) return found;
            if (found) {
                V rb=add(sub(add(a->p,candidate.arm),other->p),
                         mul(sub(a->v,other->v),candidate.time));
                if (dot(candidate.n,velocity(a,other,candidate.arm,rb))>=-1e-9) continue;
                h=candidate;
                h.a=ia; h.b=ib;
            }
        }
        for (int i=0;i<count;i++) if (b[i].im) {
            V dp=mul(b[i].v,h.time);
            b[i].p=add(b[i].p,dp);
            spin_pose(b+i,h.time);
            update_bounds(b+i);
        }
        if (h.a<0) break;
        if (nh==MAX_HITS) return -3;
        Body *a=b+h.a,*other=b+h.b;
        Pair contact={0};
        single(&contact,h.n,0,add(a->p,h.arm));
        prepare(a,other,&contact);
        solve(a,other,&contact);
        h.total=contact.pts[0].impulse;
        hits[nh++]=h;
        dt-=h.time;
    }
    return nh;
}

static int tick(World *w,double dt,double gy,int iterations,int continuous) {
    Body *b=w->bodies+w->cap;
    Hit hits[MAX_HITS];
    int nh=0;
    if (continuous) {
        for (int i=0;i<w->count;i++) {
            b[i]=w->bodies[i];
            if (b[i].im) {
                /* Position projection reuses lo as scratch and can change
                   p. Rebuild both endpoints before the first sweep. */
                update_bounds(b+i);
                b[i].v.y+=gy*dt;
            }
        }
        nh=sweep(b,w->count,dt,hits);
        if (nh<0) return nh;
    }
    V lo=V3(1e30,1e30,1e30),hi=V3(-1e30,-1e30,-1e30);
    for (int i=0;i<w->count;i++) {
        Body *t=b+i;
        if (!continuous) *t=w->bodies[i];
        if (!t->im) continue;
        if (!continuous) {
            t->v.y+=gy*dt;
            t->p=add(t->p,mul(t->v,dt));
        }
        if (!continuous) {
            V omega=mul(t->spin,.5*dt);
            Q q=t->q;
            t->q.v=add(q.v,add(mul(omega,q.w),cross(omega,q.v)));
            t->q.w=q.w-dot(omega,q.v);
            normalize(&t->q);
            update_bounds(t);
        }
        lo=V3(min2(t->p.x,lo.x),min2(t->p.y,lo.y),min2(t->p.z,lo.z));
        hi=V3(max2(t->p.x,hi.x),max2(t->p.y,hi.y),max2(t->p.z,hi.z));
    }
    V s=sub(hi,lo);
    int axis=s.x>s.y ? 0 : 1;
    if (s.z>lane(s,axis)) axis=2;
    int n=broad(w,b,axis);
    if (n<0) return n;
    if (n+nh>=max_pairs(w->cap)) return -1;
    Pair *pairs0=pairs(w);
    for (int j=0;j<iterations;j++) {
        for (int k=0;k<w->links;k++) constrain(b,joints(w)+k,dt,0);
        for (int k=0;k<n;k++) {
            Pair *m=pairs0+((j&1)?n-1-k:k);
            solve(b+m->a,b+m->b,m);
        }
    }
    /* Once broad phase has finished, reuse lo for displacement. Each pass
       measures the residual after neighbouring contacts have moved a body.
       Position error is never injected into kinetic energy. */
    for (int i=0;i<w->count;i++) b[i].lo=V3(0,0,0);
    for (int j=0;j<iterations;j++) {
        double worst=0;
        for (int k=0;k<n;k++) {
            const Pair *m=pairs0+k;
            Body *a=b+m->a,*other=b+m->b;
            double residual=m->depth-.00001-dot(sub(other->lo,a->lo),m->n);
            if (residual<=0) continue;
            worst=max2(residual,worst);
            V corr=mul(m->n,residual/(a->im+other->im));
            a->lo=sub(a->lo,mul(corr,a->im));
            other->lo=add(other->lo,mul(corr,other->im));
        }
        for (int k=0;k<w->links;k++) constrain(b,joints(w)+k,dt,1);
        if (!w->links && worst<1e-7) break;
    }
    for (int i=0;i<w->count;i++) {
        Body *t=b+i;
        t->p=add(t->p,t->lo);
        if (!(len2(t->p)<=1e16 && len2(t->v)<=1e16 && len2(t->spin)<=1e16)) return -2;
    }
    for (int i=0;i<w->count;i++) if (b[i].im) w->bodies[i]=b[i];
    for (int i=0;i<nh;i++) {
        Pair *m=pairs0+n+i;
        m->n=hits[i].n; m->depth=0; m->a=hits[i].a; m->b=hits[i].b;
        m->count=1; m->pts[0].impulse=hits[i].total;
    }
    w->impacts=nh;
    w->contacts=n+nh;
    return w->contacts;
}

/* Exactly one fixed tick. Failure leaves the public body records unchanged. */
static I advance(I addr,I hz,I iterations,I gravity_milli,int continuous) {
    if (!addr || (addr&7)) return -2;
    World *w=WORLD(addr);
    w->contacts=w->candidates=w->impacts=0;
    if (hz<15 || hz>2000 || iterations<1 || iterations>64 ||
        gravity_milli < -1000000 || gravity_milli > 1000000) return -2;
    int result=tick(w,1.0/(double)hz,.001*(double)gravity_milli,(int)iterations,continuous);
    if (result<0) w->contacts=w->candidates=0;
    return result;
}
I hs3_step(I addr,I hz,I iterations,I gravity_milli) {
    return advance(addr,hz,iterations,gravity_milli,0);
}
I hs3_ccd(I addr,I hz,I iterations,I gravity_milli) {
    return advance(addr,hz,iterations,gravity_milli,1);
}
I hs3_impacts(I addr) { return WORLD(addr)->impacts; }
/* A soft mesh has particle contacts, so disable its duplicate box proxy. */
I hs3_proxy(I addr,I index,I enabled) {
    if (!addr || (addr&7) || index<0 || index>=WORLD(addr)->count) return 0;
    WORLD(addr)->bodies[index].disabled=!enabled;
    return 1;
}
I hs3_candidates(I addr) { return WORLD(addr)->candidates; }

#ifdef __wasm__
void *memset(void *dst,int value,size_t n) {
    unsigned char *s=dst;
    for (size_t i=0;i<n;i++) s[i]=(unsigned char)value;
    return dst;
}
/* Struct copies emitted by clang in freestanding builds. */
void *memcpy(void *dst,const void *src,size_t n) {
    char *d=(char *)dst;
    const char *s=(const char *)src;
    for (size_t i=0;i<n;i++) d[i]=s[i];
    return dst;
}
#endif
