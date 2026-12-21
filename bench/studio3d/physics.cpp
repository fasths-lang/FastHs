// Matched single-thread double-precision simulation workloads.
// Measure steps only, including contact detection. Independent final-state
// checks make missing bodies, missed floors and unstable stacks visible.
#include <btBulletDynamicsCommon.h>
#include <ode/ode.h>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <memory>
#include <vector>
#include <algorithm>
using I=int64_t;
extern "C" {
I hs3_size(I);
I hs3_init(I,I,I);
I hs3_put(I,I,I);
I hs3_step(I,I,I,I);
I hs3_read(I,I,I,I);
}
using Row=std::array<double,20>;
using Rows=std::vector<Row>;
constexpr double dt=1./120.;
constexpr int steps=240;
using Clock=std::chrono::steady_clock;
static void require(bool ok){if(!ok){std::fprintf(stderr,"benchmark validation failed\n");std::exit(2);}}
static Rows initial(int mode){
    Rows v;
    int width=mode==2?8:24;
    if(mode)v.push_back({1,0,-.5,0,40,.5,40,0,0,0,1,0,0,0,0,0,0,0,.5,0});
    if(mode==3)width=16;
    for(int y=0;y<(mode==2?4:1);y++)for(int i=0;i<width*width;i++){
        double x=(i%width-width/2)*1.05,z=(i/width-width/2)*1.05;
        double height=mode==2?.31+.61*y:3.0+(i%7)*.2;
        v.push_back({double(mode==2),x,height,z,.3,.3,.3,0,0,0,1,0,0,0,0,0,0,1,.5,0});
        if(mode==3){
            auto &r=v.back();
            double angle=.11*(i%13);
            r[0]=i%2;r[8]=std::sin(angle);r[10]=std::cos(angle);
            r[11]=.9*std::sin(7*i);r[13]=.8*std::cos(i);
            r[14]=1.5*std::cos(i*3);r[15]=2*std::sin(i);r[16]=1.8;
        }
    }
    return v;
}
static void measure(const Rows &original,const Rows &final,int mode,const char *engine,int run,I nanos){
    double error=0;
    for(size_t i=mode?1:0;i<final.size();i++){
        for(double value:final[i])require(std::isfinite(value));
        double y=mode==2?.3+.6*((i-1)/64):mode?.3:original[i][2]-9.81*dt*dt*steps*(steps+1)/2;
        // Chaotic lateral motion has no single reference pose. For this case
        // measure floor penetration against each body's actual orientation.
        const auto &r=final[i];
        if(mode==3 && r[0]){
            double x=r[7],q=r[8],z=r[9],w=r[10];
            y=.3*(std::abs(2*(x*q+z*w))+std::abs(1-2*(x*x+z*z))+std::abs(2*(q*z-x*w)));
        }
        double dy=mode==3?std::max(0.,y-final[i][2]):std::abs(final[i][2]-y);
        error=std::max(error,dy);
        if(mode==3){
            require(dy<.025 && final[i][2]<2 && std::abs(final[i][1])<20 && std::abs(final[i][3])<20);
            continue;
        }
        require(dy<(mode==2?.055:mode?.003:1e-8));
        require(std::abs(final[i][1]-original[i][1])<.1 && std::abs(final[i][3]-original[i][3])<.1);
    }
    if(run>=0)std::printf("%d,%s,%zu,%d,%lld,%.10g\n",mode,engine,original.size()-(mode?1:0),run,(long long)nanos,error);
}
static void fast(const Rows &v,int mode,int run){
    I n=v.size(),size=hs3_size(n);
    std::vector<uint64_t> store((size+7)/8);
    I ptr=(I)store.data();
    require(hs3_init(ptr,size,n));
    for(I i=0;i<n;i++)require(hs3_put(ptr,i,(I)v[i].data()));
    auto start=Clock::now();
    for(int i=0;i<steps;i++)require(hs3_step(ptr,120,10,-9810)>=0);
    auto ns=std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now()-start).count();
    Rows output(n);
    require(hs3_read(ptr,0,n,(I)output.data()));
    measure(v,output,mode,"FastHs",run,ns);
}
static void bullet(const Rows &v,int mode,int run){
    static_assert(sizeof(btScalar)==8);
    btDefaultCollisionConfiguration config;
    btCollisionDispatcher dispatch(&config);
    btDbvtBroadphase broad;
    btSequentialImpulseConstraintSolver solver;
    btDiscreteDynamicsWorld world(&dispatch,&broad,&solver,&config);
    world.setGravity({0,-9.81,0});world.getSolverInfo().m_numIterations=10;
    btSphereShape sphere(.3);
    btBoxShape box({.3,.3,.3}),floor({40,.5,40});
    std::vector<std::unique_ptr<btRigidBody>> bodies;
    for(const auto &r:v){
        btCollisionShape *shape=&sphere;
        if(r[0])shape=r[17]?&box:&floor;
        btVector3 inv(0,0,0);
        if(r[17])shape->calculateLocalInertia(r[17],inv);
        auto b=std::make_unique<btRigidBody>(r[17],nullptr,shape,inv);
        btTransform t;t.setIdentity();t.setOrigin({r[1],r[2],r[3]});
        t.setRotation(btQuaternion(r[7],r[8],r[9],r[10]));
        b->setLinearVelocity({r[11],r[12],r[13]});
        b->setAngularVelocity({r[14],r[15],r[16]});
        b->setWorldTransform(t);b->setActivationState(DISABLE_DEACTIVATION);
        // Bullet combines the two friction coefficients by multiplication.
        b->setFriction(std::sqrt(.5));b->setRestitution(0);
        world.addRigidBody(b.get());bodies.push_back(std::move(b));
    }
    auto start=Clock::now();
    for(int i=0;i<steps;i++)world.stepSimulation(dt,0);
    auto ns=std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now()-start).count();
    Rows output=v;
    for(size_t i=0;i<v.size();i++){
        auto &b=*bodies[i];
        const auto &p=b.getWorldTransform();
        for(int k=0;k<3;k++){
            output[i][k+1]=p.getOrigin()[k];
            output[i][k+11]=b.getLinearVelocity()[k];output[i][k+14]=b.getAngularVelocity()[k];
        }
        for(int k=0;k<4;k++)output[i][k+7]=p.getRotation()[k];
        world.removeRigidBody(&b);
    }
    measure(v,output,mode,"Bullet",run,ns);
}
struct OdeWorld {
    dWorldID world=dWorldCreate();
    dSpaceID space=dSweepAndPruneSpaceCreate(nullptr,dSAP_AXES_XZY);
    dJointGroupID contacts=dJointGroupCreate(0);
    ~OdeWorld(){
        dJointGroupDestroy(contacts);
        dSpaceDestroy(space);
        dWorldDestroy(world);
    }
};
static void collide(void *ctx,dGeomID a,dGeomID b){
    auto &s=*static_cast<OdeWorld *>(ctx);
    dContact hits[4];
    int count=dCollide(a,b,4,&hits[0].geom,sizeof(dContact));
    for(int i=0;i<count;i++){
        auto &hit=hits[i];
        hit.surface={};
        hit.surface.mode=dContactApprox1;
        hit.surface.mu=.5;
        dJointID joint=dJointCreateContact(s.world,s.contacts,&hit);
        dJointAttach(joint,dGeomGetBody(a),dGeomGetBody(b));
    }
}
static void ode(const Rows &v,int mode,int run){
    dRandSetSeed(71);
    OdeWorld s;
    dWorldSetGravity(s.world,0,-9.81,0);
    dWorldSetAutoDisableFlag(s.world,0);
    dWorldSetQuickStepNumIterations(s.world,10);
    std::vector<dBodyID> bodies;
    for(const auto &r:v){
        dGeomID shape=r[0]?dCreateBox(s.space,2*r[4],2*r[5],2*r[6]):dCreateSphere(s.space,r[4]);
        dBodyID b=nullptr;
        if(r[17]){
            b=dBodyCreate(s.world);
            dMass m;
            if(r[0])dMassSetBoxTotal(&m,r[17],2*r[4],2*r[5],2*r[6]);
            else dMassSetSphereTotal(&m,r[17],r[4]);
            dBodySetMass(b,&m);
            dBodySetLinearVel(b,r[11],r[12],r[13]);
            dBodySetAngularVel(b,r[14],r[15],r[16]);
            dGeomSetBody(shape,b);
        }
        const dQuaternion rotation={r[10],r[7],r[8],r[9]};
        dGeomSetQuaternion(shape,rotation);
        dGeomSetPosition(shape,r[1],r[2],r[3]);
        bodies.push_back(b);
    }
    auto start=Clock::now();
    for(int i=0;i<steps;i++){
        dSpaceCollide(s.space,&s,collide);
        require(dWorldQuickStep(s.world,dt));
        dJointGroupEmpty(s.contacts);
    }
    auto ns=std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now()-start).count();
    Rows output=v;
    for(size_t i=0;i<v.size();i++){
        dBodyID b=bodies[i];
        if(!b)continue;
        std::copy_n(dBodyGetPosition(b),3,&output[i][1]);
        std::copy_n(dBodyGetLinearVel(b),3,&output[i][11]);
        std::copy_n(dBodyGetAngularVel(b),3,&output[i][14]);
        const auto *q=dBodyGetQuaternion(b);
        std::copy_n(q+1,3,&output[i][7]);
        output[i][10]=q[0];
    }
    measure(v,output,mode,"ODE",run,ns);
}
int main(){
    static_assert(sizeof(dReal)==8);
    require(dInitODE2(0) && dCheckConfiguration("ODE_double_precision"));
    using Engine=void (*)(const Rows &,int,int);
    const Engine engines[]={fast,bullet,ode};
    std::printf("case,engine,bodies,run,ns,max_height_error_m\n");
    for(int mode=0;mode<4;mode++){
        const auto in=initial(mode);
        // Rotate the first engine so each occupies every slot three times.
        for(int run=-1;run<9;run++)
            for(int j=0;j<3;j++)engines[(run+3+j)%3](in,mode,run);
    }
    dCloseODE();
}
