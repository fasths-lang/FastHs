// Inline DXR 1.1 queries. The host groups triangles before analytic spheres.
RaytracingAccelerationStructure world : register(t0);
StructuredBuffer<float> scene : register(t1);
RWStructuredBuffer<float4> outputRGB : register(u0);
cbuffer Frame : register(b0) {
    uint width, height, triCount, count;
    uint first, spp, seed, hasGraph;
    float4 lens[3];
}
float3 triple(uint p) { return float3(scene[p],scene[p+1],scene[p+2]); }
float rnd(inout uint s) {
    s^=s<<13; s^=s>>17; s^=s<<5;
    return ((s>>8)+.5)/16777216.;
}
float cell(int2 p) {
    uint z=(uint(p.x)*0x9e3779b1u)^(uint(p.y)*0x85ebca77u);
    z^=z>>16; z*=0x7feb352du; z^=z>>15;
    return (z>>8)/16777216.;
}
float valueNoise(float2 uv) {
    int2 p=int2(floor(uv));
    float2 v=frac(uv),s=v*v*(3-2*v);
    return lerp(lerp(cell(p),cell(p+int2(1,0)),s.x),
                lerp(cell(p+int2(0,1)),cell(p+1),s.x),s.y);
}
struct Surface { float3 color; float rough,metal,emit,ior; };
Surface shade(uint id,float2 bary,float3 normal,float3 direction) {
    uint p=28+15*id;
    Surface m={triple(p+10),scene[p+13],0,scene[p+14],0};
    if (!hasGraph) return m;
    uint row=28+15*count+7*id;
    if(scene[row]<0) return m;
    float2 uv=.5+.5*bary;
    if(id<triCount) {
        float3 w=float3(1-bary.x-bary.y,bary);
        uv=float2(dot(w,float3(scene[row+1],scene[row+3],scene[row+5])),
                  dot(w,float3(scene[row+2],scene[row+4],scene[row+6])));
    }
    float3 reg[16];
    uint code=28+22*count+8*uint(scene[row]);
    [loop] for(uint i=0;i<=16;i++,code+=8) {
        uint op=uint(scene[code]);
        uint x=uint(scene[code+1]),y=uint(max(0.,scene[code+2])),z=uint(max(0.,scene[code+3]));
        if(!op){
            m.color=reg[x];
            if(scene[code+2]>=0)m.rough=reg[y].x;
            if(scene[code+3]>=0)m.metal=reg[z].x;
            if(scene[code+4]>=0)m.emit=100*reg[uint(scene[code+4])].x;
            m.ior=scene[code+5];
            break;
        }
        float f=scene[code+7];
        float3 v=triple(code+4);
        switch(op) {
        case 2: { int2 q=int2(floor(f*uv));v=((q.x^q.y)&1)?reg[x]:reg[y];break; }
        case 3: v=valueNoise(uv*f);break;
        case 4: v=lerp(reg[x],reg[y],reg[z].x);break;
        case 5: v=reg[x]+reg[y];break;
        case 6: v=reg[x]*reg[y];break;
        case 7: {float a=saturate(1+dot(normal,direction));v=a*a*a*a*a;break;}
        case 8: v=(int(floor(uv.x*f))&1)?reg[x]:reg[y];break;
        case 9: v=f;break;
        case 10:v=.5+.5*normal;break;
        }
        reg[i]=saturate(v);
    }
    return m;
}
struct Hit { uint id; float t; float2 uv; float3 n; bool exiting; };
bool intersect(float3 p,float3 d,float limit,bool shadow,out Hit hit) {
    RayDesc ray={p,.00001,d,limit};
    RayQuery<RAY_FLAG_NONE> q;
    q.TraceRayInline(world,shadow?RAY_FLAG_ACCEPT_FIRST_HIT_AND_END_SEARCH:0,255,ray);
    while(q.Proceed()) {
        if(q.CandidateType()==CANDIDATE_PROCEDURAL_PRIMITIVE) {
            uint row=28+15*(triCount+q.CandidatePrimitiveIndex());
            float3 delta=p-triple(row+1);
            float a=dot(delta,d),r=scene[row+4],disc=a*a-dot(delta,delta)+r*r;
            if(disc>=0) {
                float t=-a-sqrt(disc);
                if(t<=ray.TMin)t=-a+sqrt(disc);
                float endT=q.CommittedStatus()==COMMITTED_NOTHING?limit:q.CommittedRayT();
                if(t>ray.TMin && t<endT)q.CommitProceduralPrimitiveHit(t);
            }
        }
    }
    hit=(Hit)0;
    if(q.CommittedStatus()==COMMITTED_NOTHING)return false;
    if(shadow)return true;
    hit.t=q.CommittedRayT();
    bool sphere=q.CommittedStatus()==COMMITTED_PROCEDURAL_PRIMITIVE_HIT;
    hit.id=q.CommittedPrimitiveIndex()+(sphere?triCount:0);
    uint row=28+15*hit.id;
    float3 a=triple(row+1);
    if(sphere){
        hit.n=normalize(p-a+d*hit.t);
        hit.uv=hit.n.xy;
    }else{
        hit.n=normalize(cross(triple(row+4)-a,triple(row+7)-a));
        hit.uv=q.CommittedTriangleBarycentrics();
    }
    hit.exiting=dot(hit.n,d)>0;
    if(hit.exiting)hit.n=-hit.n;
    return true;
}
float3 cosineSample(float3 n,inout uint state) {
    float x,y,k;
    do{x=2*rnd(state)-1;y=2*rnd(state)-1;k=x*x+y*y;}while(k>=1);
    float3 u=normalize(cross(n,abs(n.y)<.9?float3(0,1,0):float3(1,0,0)));
    return u*x+cross(n,u)*y+n*sqrt(1-k);
}
float3 path(float3 p,float3 d,inout uint state) {
    float3 weight=1,color=0;
    [loop] for(uint i=0;i<uint(scene[24]);i++) {
        Hit h;
        if(!intersect(p,d,1e30,false,h)){
            float3 sky=float3(.27,.3,.36)+float3(.34,.46,.64)*(.5+.5*d.y);
            return color+weight*sky*scene[13];
        }
        float3 n=h.n;
        float bias=max(.000025,h.t*.000002);
        p+=h.t*d+n*bias;
        Surface m=shade(h.id,h.uv,n,d);
        color+=weight*m.color*m.emit;
        if(m.ior>0){
            float eta=h.exiting?m.ior:1/m.ior,c=saturate(-dot(n,d));
            float k=1-eta*eta*(1-c*c),a=(1-eta)/(1+eta),f=1-c;
            float reflectance=m.ior==1?0:a*a+(1-a*a)*f*f*f*f*f;
            if(k<=0||rnd(state)<reflectance)d=reflect(d,n);
            else{
                d=normalize(eta*d+(eta*c-sqrt(k))*n);
                p-=2*bias*n;
                if(!h.exiting)weight*=m.color;
            }
            continue;
        }
        float mirror=lerp((1-m.rough)*(1-m.rough)*.65,1,m.metal);
        if(scene[21]>0) {
            float x=rnd(state)-.5,z=rnd(state)-.5;
            float3 v=triple(14)+scene[17]*float3(x,0,z)-p;
            float dist=length(v);
            if(dist>.00002){
                float3 l=v/dist;
                float cosNL=dot(l,n);
                if(cosNL>0 && l.y>0 && !intersect(p,l,dist-.00001,true,h)){
                    float gain=cosNL*l.y*scene[17]*scene[17]*scene[21]*(1-mirror)/(3.14159265*dist*dist);
                    color+=weight*m.color*triple(18)*gain;
                }
            }
        }
        if(rnd(state)<mirror) {
            d=reflect(d,n);
            weight*=lerp(m.color,1,.7*(1-m.metal));
        }else{
            d=cosineSample(n,state);
            weight*=m.color;
        }
    }
    return color;
}
[numthreads(8,8,1)]
void main(uint3 pix:SV_DispatchThreadID) {
    if(pix.x>=width||pix.y>=height)return;
    uint id=pix.y*width+pix.x;
    float3 sum=first?outputRGB[id].xyz:0;
    [loop] for(uint j=first;j<first+spp;j++){
        uint s=id*0x9e3779b1u+j*0x85ebca77u+seed;
        s^=s>>16; s*=0x7feb352du;s^=s>>15;
        if(!s)s=1;
        float x=2*(pix.x+rnd(s))/width-1,y=1-2*(pix.y+rnd(s))/height;
        float3 off=float3(lens[0].w,lens[1].xy)*x+float3(lens[1].zw,lens[2].x)*y;
        bool ortho=scene[12]>0;
        sum+=path(lens[0].xyz+(ortho?off:0),normalize(lens[2].yzw+(ortho?0:off)),s);
    }
    outputRGB[id]=float4(sum,1);
}
