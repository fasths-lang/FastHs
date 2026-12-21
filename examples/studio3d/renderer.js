// Right-handed scene, +Y up. One instance buffer per primitive mesh.
const el = (id) => document.getElementById(id);
const clamp = (x, a, b) => Math.max(a, Math.min(x, b)),
  pi = Math.PI;
const plus = (a, b) => a.map((x, i) => x + b[i]),
  minus = (a, b) => a.map((x, i) => x - b[i]);
const mul = (a, s) => a.map((x) => x * s),
  dot = (a, b) => a.reduce((s, x, i) => s + x * b[i], 0);
const cross = ([a, b, c], [u, v, w]) => [b * w - c * v, c * u - a * w, a * v - b * u];
const norm = (a) => mul(a, 1 / (Math.hypot(...a) || 1));
const xyz = (q) => q.slice(0, 3);
function quatEuler([x, y, z]) {
  const [a, b, c] = [x, y, z].map((t) => (t * pi) / 360);
  const [s, t, u] = [a, b, c].map(Math.sin),
    [v, w, l] = [a, b, c].map(Math.cos);
  return [s * w * l - v * t * u, v * t * l + s * w * u, v * w * u - s * t * l, v * w * l + s * t * u];
}
function euler([x, y, z, w]) {
  return [
    Math.atan2(2 * (w * x + y * z), 1 - 2 * (x * x + y * y)),
    Math.asin(clamp(2 * (w * y - z * x), -1, 1)),
    Math.atan2(2 * (w * z + x * y), 1 - 2 * (y * y + z * z)),
  ].map((t) => (t * 180) / pi);
}
function rotate(q, p) {
  const v = xyz(q);
  return plus(p, mul(cross(v, plus(cross(v, p), mul(p, q[3]))), 2));
}
function mult(a, b) {
  const c = new Float32Array(16);
  for (let i = 0; i < 16; i++) for (let k = 0; k < 4; k++) c[i] += a[(i % 4) + k * 4] * b[(i >> 2) * 4 + k];
  return c;
}
function view(eye, target) {
  const z = norm(minus(eye, target)),
    x = norm(cross([0, 1, 0], z)),
    y = cross(z, x);
  return {
    x,
    y,
    z,
    mat: [
      x[0],
      y[0],
      z[0],
      0,
      x[1],
      y[1],
      z[1],
      0,
      x[2],
      y[2],
      z[2],
      0,
      -dot(x, eye),
      -dot(y, eye),
      -dot(z, eye),
      1,
    ],
  };
}
function ortho(x, y, n, f) {
  return [1 / x, 0, 0, 0, 0, 1 / y, 0, 0, 0, 0, -2 / (f - n), 0, 0, 0, -(f + n) / (f - n), 1];
}
const camera = {
  target: [0, 1.35, 0],
  distance: 16,
  yaw: 0.53,
  pitch: 0.44,
  orthographic: false,
  f: 2.38,
  update(w, h) {
    this.w = w;
    this.h = h;
    const a = w / h,
      t = this.pitch,
      r = this.yaw;
    this.eye = plus(
      this.target,
      mul([Math.sin(r) * Math.cos(t), Math.sin(t), Math.cos(r) * Math.cos(t)], this.distance),
    );
    Object.assign(this, view(this.eye, this.target));
    const n = 0.06,
      far = 210,
      f = this.f;
    const p = this.orthographic
      ? ortho((a * this.distance) / f, this.distance / f, n, far)
      : [f / a, 0, 0, 0, 0, f, 0, 0, 0, 0, (far + n) / (n - far), -1, 0, 0, (2 * n * far) / (n - far), 0];
    this.vp = mult(p, this.mat);
  },
  screen(p) {
    const d = minus(p, this.eye),
      l = -dot(this.z, d);
    const k = (this.h * this.f) / (2 * (this.orthographic ? this.distance : Math.max(0.001, l)));
    return [this.w * 0.5 + k * dot(this.x, d), this.h * 0.5 - k * dot(this.y, d), l];
  },
  ray(x, y) {
    const s = plus(
      mul(this.x, (2 * x - this.w) / (this.h * this.f)),
      mul(this.y, (this.h - 2 * y) / (this.h * this.f)),
    );
    return this.orthographic
      ? [plus(this.eye, mul(s, this.distance)), mul(this.z, -1)]
      : [this.eye, norm(minus(s, this.z))];
  },
};
function hitDistance(body, origin, dir) {
  const current = deformed.get(body);
  if (current) return surfaceHit(body, current, origin, dir).time;
  const q = [...mul(xyz(body.q), -1), body.q[3]];
  const p = rotate(q, minus(origin, body.p)),
    d = rotate(q, dir);
  if (!body.box) {
    const t = dot(p, d),
      k = t * t + body.h[0] ** 2 - dot(p, p);
    return k >= 0 && -t + Math.sqrt(k) >= 0 ? Math.max(0, -t - Math.sqrt(k)) : Infinity;
  }
  let a = 0,
    b = Infinity;
  for (let i = 0; i < 3; i++) {
    if (Math.abs(d[i]) < 1e-8) {
      if (Math.abs(p[i]) > body.h[i]) return Infinity;
      continue;
    }
    const t = (-body.h[i] - p[i]) / d[i],
      u = (body.h[i] - p[i]) / d[i];
    a = Math.max(a, Math.min(t, u));
    b = Math.min(b, Math.max(t, u));
    if (b < a) return Infinity;
  }
  return a;
}

// Parametric quads. A small fillet catches highlights at a box's silhouette.
function geometry(box) {
  const vertices = [],
    indices = [],
    lines = [];
  function grid(m, n, fn) {
    const base = vertices.length / 6;
    for (let i = 0; i <= m; i++)
      for (let j = 0; j <= n; j++) {
        const [p, v] = fn(i, j);
        vertices.push(...p, ...v);
        if (i && j) {
          const a = base + i * (n + 1) + j,
            b = a - 1,
            c = a - n - 2,
            d = a - n - 1;
          indices.push(a, b, c, c, d, a);
          if (box || i % 2 === 0) lines.push(a, b);
          if (box || j % 2 === 0) lines.push(a, d);
        }
      }
  }
  if (box) {
    const points = [-1, -0.974, -0.94, 0.94, 0.974, 1];
    for (let k = 0; k < 3; k++)
      for (const sign of [-1, 1]) {
        grid(5, 5, (i, j) => {
          const a = [0, 0, 0];
          a[k] = sign;
          a[(k + 1) % 3] = points[i];
          a[(k + 2) % 3] = points[j];
          const b = a.map((x) => clamp(x, -0.94, 0.94)),
            v = norm(minus(a, b));
          return [plus(b, mul(v, 0.06)), v];
        });
      }
  } else {
    grid(48, 32, (i, j) => {
      const t = (i * pi) / 24,
        r = (j * pi) / 32 - pi / 2;
      const p = [Math.cos(r) * Math.cos(t), Math.sin(r), Math.cos(r) * Math.sin(t)];
      return [p, p];
    });
  }
  return { vertices, indices, lines };
}
const vertexShader = String.raw`#version 300 es
precision highp float;
layout(location=0) in vec3 vertex;
layout(location=1) in vec3 normal;
layout(location=2) in vec3 position;
layout(location=3) in vec3 halfSize;
layout(location=4) in vec4 quat;
layout(location=5) in vec3 tint;
layout(location=6) in vec3 finish;
uniform mat4 vp,lightVP;
out vec3 world,local,N,albedo,material;
out vec4 shadow;
vec3 turn(vec3 p){return p+2.*cross(quat.xyz,cross(quat.xyz,p)+quat.w*p);}
void main(){
  world=position+turn(vertex*halfSize);
  N=normalize(turn(normal/halfSize));
  local=vertex;albedo=tint;material=finish;
  gl_Position=vp*vec4(world,1.);
  shadow=lightVP*vec4(world,1.);
}`;
const fragmentShader = String.raw`#version 300 es
precision highp float;
precision highp sampler2DShadow;
in vec3 world,local,N,albedo,material;
in vec4 shadow;
uniform sampler2DShadow depthMap;
uniform vec3 eye;
uniform int gridOn,wire;
out vec4 color;
const vec3 sun=vec3(-.445435,.801784,.400892);
float visibility(float facing){
  vec3 p=shadow.xyz*.5+.5;
  if(max(abs(p.x-.5),abs(p.y-.5))>.498||p.z>1.||p.z<=0.)return 1.;
  float z=p.z-max(.00012,.00055*(1.-facing));
  float v=0.;
  for(int i=-1;i<=1;i++)for(int j=-1;j<=1;j++)
    v+=texture(depthMap,vec3(p.xy+vec2(i,j)*1.28/2048.,z));
  return v/9.;
}
float stroke(float v,float w){return 1.-smoothstep(w,w+max(.0001,fwidth(v)),abs(v));}
float grid(vec2 t){
  vec2 a=abs(fract(t-.5)-.5)/max(fwidth(t),vec2(.00001));
  return 1.-min(min(a.x,a.y),1.);
}
void main(){
  vec3 n=normalize(N),v=normalize(eye-world),h=normalize(v+sun);
  if(material.x>.5 && material.x<1.5 && dot(n,v)<0.) n=-n;
  float nl=max(dot(n,sun),0.),nv=max(dot(n,v),0.);
  float shade=visibility(nl),spec=max(0.,dot(n,h));
  float kind=material.x,sel=material.y,rough=material.z;
  vec3 base=albedo;
  if(kind>1.5){
    // Two inset racing stripes travel with the rotating projectile.
    float y=abs(local.y);
    base=mix(base,vec3(.98,.95,.83),stroke(y-.44,.044));
    base=mix(base,vec3(.20,.085,.045),stroke(y-.543,.008));
    base*=1.-.24*stroke(local.y,.006);
  }
  if(kind<-.5){
    float r=length(world.xz);
    vec2 xz=world.xz;
    float inside=1.-smoothstep(.0,.04,max(abs(xz.x)-5.8,abs(xz.y)-4.65));
    base=mix(vec3(.18,.205,.236),vec3(.265,.306,.353),inside);
    if(gridOn==1){
      base+=vec3(.11)*grid(xz)*(.36+.64*inside);
      base+=vec3(.075)*grid(xz/5.);
    }
    float edge=max(abs(xz.x)-5.62,abs(xz.y)-4.47);
    base=mix(base,vec3(.62,.70,.76),.74*stroke(edge,.009));
    float dash=step(.53,fract((xz.x+xz.y)*2.8));
    if(abs(xz.x)>4.05 && abs(xz.x)<5.50)
      base=mix(base,vec3(1.,.63,.22),dash*stroke(abs(xz.y)-4.26,.075));
    if(xz.y>-1.4&&xz.y<4.31){
      base=mix(base,vec3(.54,.64,.7),.67*stroke(abs(xz.x)-1.45,.018));
      float arrow=1.-smoothstep(.085,.115,abs(fract((xz.y-.61*abs(xz.x))/.65)-.5));
      if(abs(xz.x)<.54 && xz.y<1.45 && xz.y>-.7)base=mix(base,vec3(.79,.87,.9),.8*arrow);
    }
    if(gridOn==1 && inside<.5){
      base=mix(base,vec3(.68,.27,.23),.55*stroke(xz.y,.009));
      base=mix(base,vec3(.23,.57,.84),.55*stroke(xz.x,.009));
    }
    base*=1.-.61*smoothstep(7.,23.,r);
  }
  if(wire==1 && kind>=-.5){color=vec4(mix(base,vec3(.42,1.,.86),.27+sel*.6),1.);return;}
  vec3 r=reflect(-v,n);
  float sky=.5+.5*n.y;
  vec3 indirect=mix(vec3(.18,.16,.16),vec3(.56,.67,.82),sky);
  vec3 key=vec3(1.10,1.01,.89)*nl*(.12+.88*shade);
  float rim=pow(1.-nv,3.);
  float softbox=smoothstep(.925,.998,dot(r,normalize(vec3(.75,.68,-.25))));
  float gloss=pow(spec,mix(170.,17.,rough))*(1.-.76*rough);
  vec3 lit=pow(max(base,vec3(.001)),vec3(2.2))*(indirect+key);
  lit+=vec3(1.,.97,.89)*gloss*shade*(kind<-.5?.055:.54);
  lit+=vec3(.65,.81,1.)*(softbox*.32+rim*.15)*(1.-rough);
  lit+=vec3(.2,.72,.54)*sel*pow(1.-nv,5.);
  vec3 rgb=pow(max(lit,vec3(0.)),vec3(1./2.2));
  float fog=smoothstep(16.,39.,length(world.xz));
  color=vec4(mix(rgb,vec3(.115,.13,.153),fog),1.);
}`;

function createProgram(gl, v, f) {
  const p = gl.createProgram();
  for (const [type, source] of [
    [gl.VERTEX_SHADER, v],
    [gl.FRAGMENT_SHADER, f],
  ]) {
    const s = gl.createShader(type);
    gl.shaderSource(s, source);
    gl.compileShader(s);
    if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
    gl.attachShader(p, s);
    gl.deleteShader(s);
  }
  gl.linkProgram(p);
  if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
  const u = { p };
  for (const k of ['vp', 'lightVP', 'eye', 'depthMap', 'gridOn', 'wire']) u[k] = gl.getUniformLocation(p, k);
  return u;
}

class Renderer {
  constructor(canvas) {
    const gl = (this.gl = canvas.getContext('webgl2', {
      alpha: false,
      antialias: true,
      preserveDrawingBuffer: true,
    }));
    if (!gl) throw new Error('Browser does not support WebGL 2');
    const program = (v, f) => createProgram(gl, v, f);
    this.main = program(vertexShader, fragmentShader);
    this.shadow = program(vertexShader, '#version 300 es\nprecision highp float;void main(){}');
    // A soft contact patch under each instance complements the directional
    // shadow. Derive the footprint from the projected half axes.
    this.contact = program(
      `#version 300 es
precision highp float;
layout(location=2) in vec3 position;
layout(location=3) in vec3 halfSize;
layout(location=4) in vec4 quat;
uniform mat4 vp;
uniform int sphere;
out vec2 uv;
out float strength;
vec3 turn(vec3 v){return v+2.*cross(quat.xyz,cross(quat.xyz,v)+quat.w*v);}
void main(){
  vec3 h=halfSize;
  if(sphere==0) h=abs(turn(vec3(h.x,0,0)))+abs(turn(vec3(0,h.y,0)))+abs(turn(vec3(0,0,h.z)));
  float gap=max(0.,position.y-h.y);
  uv=vec2(float(gl_VertexID&1),float(gl_VertexID>>1))*2.-1.;
  strength=exp(-gap*3./max(.15,min(h.x,h.z)));
  vec2 xz=position.xz+uv*(h.xz*1.7+vec2(.2+gap*.14));
  gl_Position=vp*vec4(xz.x,.005,xz.y,1.);
}`,
      `#version 300 es
precision highp float;
in vec2 uv;
in float strength;
out vec4 color;
void main(){
  float a=1.-smoothstep(.04,1.,dot(uv,uv));
  color=vec4(.025,.04,.065,.57*a*a*strength);
}`,
    );
    this.contact.sphere = gl.getUniformLocation(this.contact.p, 'sphere');
    this.light = mult(ortho(10, 10, 0.1, 50), view([-10, 18, 9], [0, 0, 0]).mat);
    const tex = (this.tex = gl.createTexture());
    gl.bindTexture(gl.TEXTURE_2D, tex);
    gl.texImage2D(
      gl.TEXTURE_2D,
      0,
      gl.DEPTH_COMPONENT24,
      2048,
      2048,
      0,
      gl.DEPTH_COMPONENT,
      gl.UNSIGNED_INT,
      null,
    );
    for (const [k, v] of [
      [gl.TEXTURE_MAG_FILTER, gl.LINEAR],
      [gl.TEXTURE_MIN_FILTER, gl.LINEAR],
      [gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE],
      [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE],
      [gl.TEXTURE_COMPARE_MODE, gl.COMPARE_REF_TO_TEXTURE],
      [gl.TEXTURE_COMPARE_FUNC, gl.LEQUAL],
    ])
      gl.texParameteri(gl.TEXTURE_2D, k, v);
    this.fb = gl.createFramebuffer();
    gl.bindFramebuffer(gl.FRAMEBUFFER, this.fb);
    gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.DEPTH_ATTACHMENT, gl.TEXTURE_2D, tex, 0);
    gl.drawBuffers([gl.NONE]);
    gl.readBuffer(gl.NONE);
    if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE)
      throw new Error('Cannot create shadow map');
    gl.bindFramebuffer(gl.FRAMEBUFFER, null);
    this.makeMesh = (m) => {
      const g = { data: new Float32Array((LIMIT + 1) * 16), num: 0 };
      g.vao = gl.createVertexArray();
      gl.bindVertexArray(g.vao);
      gl.bindBuffer(gl.ARRAY_BUFFER, (g.vertices = gl.createBuffer()));
      gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(m.vertices), gl.STATIC_DRAW);
      for (let i = 0; i < 2; i++) {
        gl.enableVertexAttribArray(i);
        gl.vertexAttribPointer(i, 3, gl.FLOAT, false, 24, i * 12);
      }
      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, (g.indices = gl.createBuffer()));
      gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, new Uint32Array(m.indices.concat(m.lines)), gl.STATIC_DRAW);
      g.tris = m.indices.length;
      g.lines = m.lines.length;
      g.instances = gl.createBuffer();
      gl.bindBuffer(gl.ARRAY_BUFFER, g.instances);
      gl.bufferData(gl.ARRAY_BUFFER, g.data.byteLength, gl.DYNAMIC_DRAW);
      let start = 0;
      for (const [i, size] of [3, 3, 4, 3, 3].entries()) {
        gl.enableVertexAttribArray(i + 2);
        gl.vertexAttribPointer(i + 2, size, gl.FLOAT, false, 64, start * 4);
        gl.vertexAttribDivisor(i + 2, 1);
        start += size;
      }
      return g;
    };
    this.meshes = [true, false, true].map((box) => this.makeMesh(geometry(box)));
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
  }
  dispose(i) {
    const gl = this.gl,
      g = this.meshes[i];
    if (!g || i < 3) return;
    gl.deleteVertexArray(g.vao);
    for (const buf of [g.vertices, g.indices, g.instances]) gl.deleteBuffer(buf);
    this.meshes[i] = null;
  }
  draw(objects, selected, grid, wire) {
    const gl = this.gl,
      canvas = gl.canvas;
    const w = canvas.clientWidth,
      h = canvas.clientHeight,
      dpr = Math.min(1.75, window.devicePixelRatio, 2050 / w);
    if (!w || !h) return;
    if (canvas.width !== Math.round(w * dpr) || canvas.height !== Math.round(h * dpr)) {
      canvas.width = Math.round(w * dpr);
      canvas.height = Math.round(h * dpr);
    }
    camera.update(w, h);
    for (const g of this.meshes) if (g) g.num = 0;
    for (const b of objects) {
      const g = this.meshes[deformed.get(b)?.gpu ?? b.mesh ?? (b.floor ? 2 : b.box ? 0 : 1)];
      const j = 16 * g.num++,
        v = g.data;
      v.set(b.p, j);
      v.set(b.h, j + 3);
      v.set(b.q, j + 6);
      const col = parseInt(b.color.slice(1), 16);
      v[j + 10] = (col >> 16) / 255;
      v[j + 11] = ((col >> 8) & 255) / 255;
      v[j + 12] = (col & 255) / 255;
      v[j + 13] = b.floor ? -1 : b.mesh ? 1 : b.stripe ? 2 : 0;
      v[j + 14] = b === selected ? 1 : 0;
      v[j + 15] = b.rough;
    }
    this.triangles = 0;
    this.draws = 0;
    for (const g of this.meshes)
      if (g?.num) {
        this.triangles += (g.tris * g.num) / 3;
        gl.bindBuffer(gl.ARRAY_BUFFER, g.instances);
        gl.bufferSubData(gl.ARRAY_BUFFER, 0, g.data, 0, g.num * 16);
      }
    const pass = (program, depth) => {
      gl.useProgram(program.p);
      gl.uniformMatrix4fv(program.vp, false, depth ? this.light : camera.vp);
      if (!depth) {
        gl.uniformMatrix4fv(program.lightVP, false, this.light);
        gl.uniform3fv(program.eye, camera.eye);
        gl.uniform1i(program.gridOn, grid ? 1 : 0);
        gl.uniform1i(program.wire, wire ? 1 : 0);
        gl.bindTexture(gl.TEXTURE_2D, this.tex);
        gl.uniform1i(program.depthMap, 0);
      }
      for (const [i, g] of this.meshes.entries()) {
        if (!g?.num || (depth && i === 2)) continue;
        const lines = !depth && wire && i !== 2;
        gl.bindVertexArray(g.vao);
        gl.drawElementsInstanced(
          lines ? gl.LINES : gl.TRIANGLES,
          lines ? g.lines : g.tris,
          gl.UNSIGNED_INT,
          lines ? g.tris * 4 : 0,
          g.num,
        );
        this.draws++;
      }
    };
    gl.bindTexture(gl.TEXTURE_2D, null);
    gl.bindFramebuffer(gl.FRAMEBUFFER, this.fb);
    gl.viewport(0, 0, 2048, 2048);
    gl.clear(gl.DEPTH_BUFFER_BIT);
    if (!wire) pass(this.shadow, true);
    gl.bindFramebuffer(gl.FRAMEBUFFER, null);
    gl.viewport(0, 0, canvas.width, canvas.height);
    gl.clearColor(0.115, 0.13, 0.153, 1);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    pass(this.main, false);
    if (!wire && camera.eye[1] > 0.005) {
      gl.enable(gl.BLEND);
      gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
      gl.depthMask(false);
      gl.useProgram(this.contact.p);
      gl.uniformMatrix4fv(this.contact.vp, false, camera.vp);
      for (const [i, g] of this.meshes.entries())
        if (g?.num && i !== 2) {
          gl.uniform1i(this.contact.sphere, i === 1 ? 1 : 0);
          gl.bindVertexArray(g.vao);
          gl.drawArraysInstanced(gl.TRIANGLE_STRIP, 0, 4, g.num);
          this.draws++;
        }
      gl.depthMask(true);
      gl.disable(gl.BLEND);
    }
  }
}
