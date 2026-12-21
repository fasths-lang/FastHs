// The CPU builds the same BVH for both devices. Offsets below count
// scalar words, not bytes. A pixel belongs to one invocation in every pass.
@group(0) @binding(0) var<storage,read> cfg:array<f32>;
@group(0) @binding(1) var<storage,read> data:array<f32>;
@group(0) @binding(2) var<storage,read_write> accum:array<vec4f>;
struct Ray { origin:vec3f, dir:vec3f }
struct Hit { dist:f32, id:i32, n:vec3f, uv:vec2f, exiting:bool }
struct Material { base:vec3f, rough:f32, metal:f32, emit:f32, ior:f32 }
var<private> seed:u32;
fn xyz(i:u32)->vec3f { return vec3f(data[i],data[i+1],data[i+2]); }
fn param(i:u32)->vec3f { return vec3f(cfg[i],cfg[i+1],cfg[i+2]); }
fn rnd()->f32 {
    seed^=seed<<13u; seed^=seed>>17u; seed^=seed<<5u;
    return (f32(seed>>8u)+0.5)/16777216.0;
}
fn cell(x:i32,y:i32)->f32 {
    var z=(u32(x)*0x9e3779b1u) ^ (u32(y)*0x85ebca77u);
    z^=z>>16u;z*=0x7feb352du;z^=z>>15u;
    return f32(z>>8u)/16777216.0;
}
fn noise(uv:vec2f)->f32 {
    let k=vec2i(floor(uv));
    let f=fract(uv);
    let s=f*f*(3.-2.*f);
    let a=mix(cell(k.x,k.y),cell(k.x+1,k.y),s.x);
    let b=mix(cell(k.x,k.y+1),cell(k.x+1,k.y+1),s.x);
    return mix(a,b,s.y);
}
fn shade(h:Hit,r:Ray)->Material {
    let id=u32(h.id);
    let j=15u*id;
    var m=Material(xyz(j+10),data[j+13],0.,data[j+14],0.);
    if(cfg[31]==0.){return m;}
    let count=u32(cfg[28]);
    let k=34u*count+7u*id;
    if(data[k]<0.){return m;}
    let weights=vec3f(1.-h.uv.x-h.uv.y,h.uv);
    var uv=vec2f(dot(weights,vec3f(data[k+1],data[k+3],data[k+5])),
                 dot(weights,vec3f(data[k+2],data[k+4],data[k+6])));
    if(data[j]>0.){uv=0.5+0.5*h.uv;}
    var reg:array<vec3f,16>;
    for(var i=0u;i<=16u;i++){
        let p=41u*count+8u*(u32(data[k])+i);
        let code=u32(data[p]);
        let a=u32(data[p+1]);
        let b=u32(max(0.,data[p+2]));
        let c=u32(max(0.,data[p+3]));
        let scale=data[p+7];
        if(code==0u){
            m.base=reg[a];
            m.ior=data[p+5];
            if(data[p+2]>=0.){m.rough=reg[b].x;}
            if(data[p+3]>=0.){m.metal=reg[c].x;}
            if(data[p+4]>=0.){m.emit=100.*reg[u32(data[p+4])].x;}
            return m;
        }
        var value=xyz(p+4);
        switch code {
            case 2u: {
                let q=vec2i(floor(uv*scale));
                value=select(reg[b],reg[a],((q.x^q.y)&1)!=0);
            }
            case 3u: {value=vec3f(noise(uv*scale));}
            case 4u: {value=mix(reg[a],reg[b],reg[c].x);}
            case 5u: {value=reg[a]+reg[b];}
            case 6u: {value=reg[a]*reg[b];}
            case 7u: {let f=saturate(1.+dot(h.n,r.dir));value=vec3f(f*f*f*f*f);}
            case 8u: {value=select(reg[b],reg[a],(i32(floor(uv.x*scale))&1)!=0);}
            case 9u: {value=vec3f(scale);}
            case 10u: {value=0.5+0.5*h.n;}
            default: {}
        }
        reg[i]=saturate(value);
    }
    return m;
}
fn intersect(id:u32,r:Ray,prev:Hit)->Hit {
    let j=id*15u;
    let a=xyz(j+1);
    let rel=r.origin-a;
    var normal:vec3f;
    var uv:vec2f;
    var t:f32;
    if(data[j]>0.){
        let radius=data[j+4];
        let b=dot(rel,r.dir);
        let disc=b*b-dot(rel,rel)+radius*radius;
        if(disc<0.){return prev;}
        let d=sqrt(disc);
        t=-b-d;
        if(t<=1e-5){t=-b+d;}
        if(t<=1e-5||t>=prev.dist){return prev;}
        normal=normalize(rel+r.dir*t);
        uv=normal.xy;
    }else{
        let e=xyz(j+4)-a;
        let f=xyz(j+7)-a;
        let v=cross(r.dir,f);
        let det=dot(v,e);
        if(abs(det)<1e-11){return prev;}
        let q=cross(rel,e);
        uv=vec2f(dot(rel,v),dot(q,r.dir))/det;
        if(any(uv<vec2f(0.))||uv.x+uv.y>1.){return prev;}
        t=dot(q,f)/det;
        if(t<=1e-5||t>=prev.dist){return prev;}
        normal=normalize(cross(e,f));
    }
    let exiting=dot(normal,r.dir)>0.;
    return Hit(t,i32(id),select(normal,-normal,exiting),uv,exiting);
}
fn closest(r:Ray,limit:f32,shadow:bool)->Hit {
    let n=u32(cfg[28]);
    var hit=Hit(limit,-1,vec3f(0.),vec2f(0.),false);
    var stack:array<u32,64>;
    var size=1u;
    stack[0]=0u;
    let inv=1./select(r.dir,vec3f(1e-30),abs(r.dir)<vec3f(1e-30));
    while(size>0u){
        size--;
        let i=16u*n+9u*stack[size];
        let a=(xyz(i)-r.origin)*inv;
        let b=(xyz(i+3)-r.origin)*inv;
        let lo=min(a,b);
        let hi=max(a,b);
        if(max(max(lo.x,lo.y),max(lo.z,0.))>min(min(hi.x,hi.y),min(hi.z,hit.dist))){continue;}
        let child=u32(data[i+8]);
        if(child!=0u){
            stack[size]=child; stack[size+1]=child+1; size+=2;
        }else{
            let first=15u*n+u32(data[i+6]);
            let end=first+u32(data[i+7]);
            for(var j=first;j<end;j++){
                hit=intersect(u32(data[j]),r,hit);
                if(shadow&&hit.id>=0){return hit;}
            }
        }
    }
    return hit;
}
fn cosine(n:vec3f)->vec3f {
    var x:f32;var y:f32;var s:f32;
    loop{
        x=2.*rnd()-1.;y=2.*rnd()-1.;s=x*x+y*y;
        if(s<1.){break;}
    }
    let u=normalize(cross(n,select(vec3f(1.,0.,0.),vec3f(0.,1.,0.),abs(n.y)<.9)));
    return u*x+cross(n,u)*y+n*sqrt(1.-s);
}
fn path(input:Ray)->vec3f {
    var r=input;
    var weight=vec3f(1.);
    var color=vec3f(0.);
    for(var step=0;step<i32(cfg[24]);step++){
        let h=closest(r,1e30,false);
        if(h.id<0){
            let sky=vec3f(.27,.30,.36)+vec3f(.34,.46,.64)*(.5+.5*r.dir.y);
            return color+weight*sky*cfg[13];
        }
        let n=h.n;
        let p=r.origin+r.dir*h.dist+n*max(.000025,h.dist*0.000002);
        let m=shade(h,r);
        color+=weight*m.base*m.emit;
        if(m.ior>0.){
            let eta=select(1./m.ior,m.ior,h.exiting);
            let cosine=saturate(-dot(r.dir,n));
            let k=1.-eta*eta*(1.-cosine*cosine);
            let a=(1.-eta)/(1.+eta);
            let f=1.-cosine;
            let refl=select(a*a+(1.-a*a)*f*f*f*f*f,0.,m.ior==1.);
            if(k<=0.||rnd()<refl){
                r.dir=reflect(r.dir,n);
                r.origin=p;
            }else{
                r.dir=normalize(eta*r.dir+(eta*cosine-sqrt(k))*n);
                r.origin=p-2.*n*max(.000025,h.dist*.000002);
                if(!h.exiting){weight*=m.base;}
            }
            continue;
        }
        let mirror=mix((1.-m.rough)*(1.-m.rough)*.65,1.,m.metal);
        if(cfg[21]>0.){
            let dx=rnd()-.5;
            let dz=rnd()-.5;
            let delta=param(14)+cfg[17]*vec3f(dx,0.,dz)-p;
            let dist=length(delta);
            if(dist>1e-5){
                let d=delta/dist;
                let c=dot(n,d);
                if(c>0.&&d.y>0.){
                    let obstacle=closest(Ray(p,d),dist-.00001,true);
                    if(obstacle.id<0){
                        let gain=c*d.y*cfg[17]*cfg[17]*cfg[21]*(1.-mirror)/(3.14159265*dist*dist);
                        color+=weight*m.base*param(18)*gain;
                    }
                }
            }
        }
        if(rnd()<mirror){
            r.dir=reflect(r.dir,n);
            weight*=mix(m.base,vec3f(1.),.7*(1.-m.metal));
        }else{
            r.dir=cosine(n);
            weight*=m.base;
        }
        r.origin=p;
    }
    return color;
}
@compute @workgroup_size(8,8)
fn main(@builtin(global_invocation_id) gid:vec3u) {
    let width=u32(cfg[29]);
    let height=u32(cfg[30]);
    if(gid.x>=width||gid.y>=height){return;}
    let id=gid.y*width+gid.x;
    var sum=accum[id].xyz;
    let begin=u32(cfg[22]);
    for(var i=begin;i<begin+u32(cfg[23]);i++){
        seed=id*0x9e3779b1u+i*0x85ebca77u+u32(cfg[27]);
        seed^=seed>>16u;seed*=0x7feb352du;seed^=seed>>15u;
        if(seed==0u){seed=1u;}
        let x=2.*(f32(gid.x)+rnd())/f32(width)-1.;
        let y=1.-2.*(f32(gid.y)+rnd())/f32(height);
        let off=param(3)*x+param(6)*y;
        var ray=Ray(param(0),normalize(param(9)+off));
        if(cfg[12]>0.){ray=Ray(param(0)+off,normalize(param(9)));}
        sum+=path(ray);
    }
    accum[id]=vec4f(sum,1.);
}

// Centre-ray guides stay on the adapter. Each filter invocation reads one
// plane and writes a distinct one, with a pass boundary before swapping.
@group(0) @binding(3) var<storage,read_write> normals:array<vec4f>;
@group(0) @binding(4) var<storage,read_write> albedo:array<vec4f>;
@group(0) @binding(5) var<storage,read_write> dst:array<vec4f>;
@group(0) @binding(6) var<storage,read_write> display:array<u32>;

@compute @workgroup_size(8,8)
fn guides(@builtin(global_invocation_id) gid:vec3u) {
    let size=vec2u(u32(cfg[29]),u32(cfg[30]));
    if(any(gid.xy>=size)){return;}
    let i=gid.y*size.x+gid.x;
    let uv=(vec2f(gid.xy)+.5)/vec2f(size);
    let off=param(3)*(2.*uv.x-1.)+param(6)*(1.-2.*uv.y);
    var ray=Ray(param(0),normalize(param(9)+off));
    if(cfg[12]>0.){ray=Ray(param(0)+off,normalize(param(9)));}
    let hit=closest(ray,1e30,false);
    if(hit.id<0){
        normals[i]=vec4f(0.);
        albedo[i]=vec4f(0.);
    }else{
        normals[i]=vec4f(hit.n,hit.dist);
        albedo[i]=vec4f(shade(hit,ray).base,1.);
    }
}
@compute @workgroup_size(8,8)
fn denoise(@builtin(global_invocation_id) gid:vec3u) {
    let size=vec2u(u32(cfg[29]),u32(cfg[30]));
    if(any(gid.xy>=size)){return;}
    let i=gid.y*size.x+gid.x;
    let passId=u32(cfg[33]);
    let stride=i32(1u<<passId);
    let norm=normals[i];
    let base=albedo[i];
    let center=accum[i].xyz/cfg[32];
    var sum=4.*center;
    var weights=4.;
    for(var y=-1;y<=1;y++){
        for(var x=-1;x<=1;x++){
            let p=vec2i(gid.xy)+stride*vec2i(x,y);
            if((x==0&&y==0)||any(p<vec2i(0))||any(p>=vec2i(size))){continue;}
            let j=u32(p.y)*size.x+u32(p.x);
            let other=normals[j];
            if((norm.w==0.)!=(other.w==0.)){continue;}
            let dn=norm.xyz-other.xyz;
            let dc=base.xyz-albedo[j].xyz;
            let dz=(norm.w-other.w)/(.0001+.015*f32(stride)*abs(norm.w));
            let color=accum[j].xyz/cfg[32];
            let dl=color-center;
            let dist=24.*dot(dn,dn)+100.*dot(dc,dc)+dz*dz+
                (cfg[33]+1.)*dot(dl,dl)/(.05+dot(center,center)+dot(color,color));
            let w=select(2.,1.,x!=0&&y!=0)/(1.+dist);
            weights+=w;
            sum+=w*color;
        }
    }
    dst[i]=vec4f(sum/weights,1.);
}
@compute @workgroup_size(8,8)
fn tonemap(@builtin(global_invocation_id) gid:vec3u) {
    let size=vec2u(u32(cfg[29]),u32(cfg[30]));
    if(any(gid.xy>=size)){return;}
    let i=gid.y*size.x+gid.x;
    let color=accum[i].xyz/cfg[32];
    let ok=accum[i].w==1.&&all(color>=vec3f(0.))&&all(color<vec3f(1e30));
    display[i]=select(0u,pack4x8unorm(vec4f(sqrt(color/(1.+color)),1.)),ok);
}
