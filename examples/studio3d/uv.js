// UVs are per polygon corner, so unwrapping never splits the physics mesh.
function unwrapMesh({ points, faces }, method) {
  const lo = [Infinity, Infinity, Infinity],
    hi = lo.map((x) => -x);
  for (const p of points)
    p.forEach((x, i) => {
      lo[i] = Math.min(lo[i], x);
      hi[i] = Math.max(hi[i], x);
    });
  const center = mul(plus(lo, hi), 0.5);
  const unit = (p) => p.map((x, i) => (hi[i] === lo[i] ? 0.5 : (x - lo[i]) / (hi[i] - lo[i])));
  const side = Math.ceil(Math.sqrt(faces.length));
  return faces.map((f, j) => {
    const p = f.map((i) => points[i]);
    if (method === 'sphere') {
      const coords = p.map((v) => {
        const [x, y, z] = norm(minus(v, center));
        return [0.5 + Math.atan2(z, x) / (2 * pi), 0.5 + Math.asin(clamp(y, -1, 1)) / pi];
      });
      const us = coords.map((pair) => pair[0]);
      if (Math.max(...us) - Math.min(...us) > 0.5) for (const q of coords) if (q[0] < 0.5) q[0]++;
      return coords;
    }
    if (method === 'xy' || method === 'xz') return p.map(unit).map((q) => [q[0], q[method === 'xy' ? 1 : 2]]);
    const n = faceNormal(p),
      k = n.map(Math.abs).indexOf(Math.max(...n.map(Math.abs)));
    const u = (k + 1) % 3,
      v = (k + 2) % 3;
    if (method === 'box')
      return p
        .map(unit)
        .map((q) => [
          (k + 0.04 + 0.92 * (n[k] < 0 ? 1 - q[u] : q[u])) / 3,
          (+(n[k] < 0) + 0.04 + 0.92 * q[v]) / 2,
        ]);
    const tangent = norm(cross(n, Math.abs(n[1]) > 0.9 ? [1, 0, 0] : [0, 1, 0])),
      bitangent = cross(n, tangent);
    const xy = p.map((q) => [dot(q, tangent), dot(q, bitangent)]);
    const low = [0, 1].map((k) => Math.min(...xy.map((q) => q[k]))),
      high = [0, 1].map((k) => Math.max(...xy.map((q) => q[k])));
    const scale = 0.91 / Math.max(1e-10, ...minus(high, low));
    const c = mul(plus(low, high), 0.5);
    return xy.map((q) =>
      mul(plus([(j % side) + 0.5, Math.floor(j / side) + 0.5], mul(minus(q, c), scale)), 1 / side),
    );
  });
}
// Independent view of the same corner coordinates. Derivatives supply the
// flat normal and smooth the checker near the sampling limit.
function checkerPreview({ points, faces }) {
  const canvas = el('uvPreview'),
    gl = canvas.getContext('webgl2', { alpha: false, antialias: true, preserveDrawingBuffer: true });
  if (!gl) {
    canvas.hidden = true;
    return { show() {}, dispose() {} };
  }
  const { p } = createProgram(
    gl,
    `#version 300 es
layout(location=0) in vec3 vertex;
layout(location=1) in vec3 corner;
uniform vec4 rotation;
out vec3 coord;
out vec3 surface;
void main(){
  vec3 w=rotation.xyz;
  surface=vertex+2.*cross(w,cross(w,vertex)+rotation.w*vertex);
  gl_Position=vec4(surface.xy,-surface.z,1.);
  coord=corner;
}`,
    `#version 300 es
precision highp float;
in vec3 coord;
in vec3 surface;
out vec4 color;
void main(){
  vec2 q=coord.xy*16.;
  vec2 band=clamp((abs(fract(q*.5)-.5)*2.-.5)/max(fwidth(q),vec2(.001)),-.5,.5);
  float c=.5+2.*band.x*band.y;
  vec3 n=normalize(cross(dFdx(surface),dFdy(surface)));
  vec3 light=mix(vec3(.26,.84,.75),vec3(1.,.59,.25),coord.z);
  vec3 pigment=mix(vec3(.10,.17,.20),light,c);
  color=vec4(pigment*(.57+.5*dot(n,normalize(vec3(-.4,.6,1.)))),1.);
}`,
  );
  const rotation = gl.getUniformLocation(p, 'rotation');
  const lo = [Infinity, Infinity, Infinity],
    hi = lo.map((x) => -x);
  for (const p of points)
    p.forEach((x, i) => {
      lo[i] = Math.min(lo[i], x);
      hi[i] = Math.max(hi[i], x);
    });
  const center = mul(plus(lo, hi), 0.5);
  let radius = 1e-7;
  for (const p of points) radius = Math.max(radius, Math.hypot(...minus(p, center)));
  const tris = triangles(faces),
    data = new Float32Array(tris.length * 18);
  const positions = points.map((p) => mul(minus(p, center), 0.91 / radius));
  tris.forEach((f, i) => f.forEach((j, k) => data.set(positions[j], 18 * i + 6 * k)));
  gl.useProgram(p);
  const buffer = gl.createBuffer();
  gl.bindBuffer(gl.ARRAY_BUFFER, buffer);
  for (let i = 0; i < 2; i++) {
    gl.enableVertexAttribArray(i);
    gl.vertexAttribPointer(i, 3, gl.FLOAT, false, 24, 12 * i);
  }
  gl.enable(gl.DEPTH_TEST);
  gl.clearColor(0.067, 0.078, 0.098, 1);
  let pitch = 22,
    yaw = -32,
    last;
  function render() {
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    gl.uniform4fv(rotation, quatEuler([pitch, yaw, 0]));
    gl.drawArrays(gl.TRIANGLES, 0, tris.length * 3);
  }
  canvas.onpointerdown = (e) => {
    last = [e.clientX, e.clientY];
    canvas.setPointerCapture(e.pointerId);
  };
  canvas.onpointermove = (e) => {
    if (!last) return;
    yaw += (e.clientX - last[0]) * 0.6;
    pitch += (e.clientY - last[1]) * 0.6;
    last = [e.clientX, e.clientY];
    render();
  };
  canvas.onlostpointercapture = () => {
    last = null;
  };
  return {
    show(uv, active) {
      let off = 3;
      for (const f of uv) {
        const selected = +f.some((q) => active.has(q));
        for (let i = 2; i < f.length; i++)
          for (const q of [f[0], f[i - 1], f[i]]) {
            data[off] = q[0];
            data[off + 1] = q[1];
            data[off + 2] = selected;
            off += 6;
          }
      }
      gl.bufferData(gl.ARRAY_BUFFER, data, gl.DYNAMIC_DRAW);
      render();
    },
    dispose() {
      canvas.onpointerdown = canvas.onpointermove = canvas.onlostpointercapture = null;
      gl.useProgram(null);
      gl.deleteBuffer(buffer);
      gl.deleteProgram(p);
    },
  };
}

function editUV(b) {
  const mesh = currentMesh(b),
    canvas = el('uvCanvas'),
    ctx = canvas.getContext('2d'),
    w = canvas.width,
    margin = 28;
  const dialog = el('uvDialog'),
    size = w - 2 * margin;
  let uv = b.uv ? copy(b.uv) : unwrapMesh(mesh, el('uvMethod').value);
  let drag = null;
  const active = new Set();
  const preview = checkerPreview(mesh);
  dialog.onclose = () => preview.dispose();
  function draw() {
    preview.show(uv, active);
    ctx.fillStyle = '#111419';
    ctx.fillRect(0, 0, w, w);
    for (let y = 0; y < 16; y++)
      for (let x = 0; x < 16; x++) {
        ctx.fillStyle = (x + y) % 2 ? '#313947' : '#242b36';
        ctx.fillRect(margin + (x * size) / 16, margin + (y * size) / 16, size / 16 + 1, size / 16 + 1);
      }
    ctx.lineWidth = 1.5;
    ctx.strokeStyle = '#677482';
    ctx.strokeRect(margin, margin, size, size);
    for (const f of uv) {
      const picked = f.some((q) => active.has(q));
      ctx.strokeStyle = picked ? '#ffb46b' : '#6de5ce';
      ctx.fillStyle = picked ? '#ff954c38' : '#6de5ce0c';
      ctx.beginPath();
      f.forEach(([u, v], i) => ctx[i ? 'lineTo' : 'moveTo'](margin + u * size, w - margin - v * size));
      ctx.closePath();
      ctx.fill();
      ctx.stroke();
      if (uv.length <= 1000 || picked)
        for (const q of f) {
          ctx.fillStyle = active.has(q) ? '#ffad59' : '#e7f6ff';
          ctx.fillRect(margin + q[0] * size - 3, w - margin - q[1] * size - 3, 6, 6);
        }
    }
    el('uvStatus').textContent = uv.length + ' Faces · Selected ' + active.size + ' corners';
  }
  function all() {
    active.clear();
    for (const f of uv) for (const p of f) active.add(p);
  }
  function coords(e) {
    const r = canvas.getBoundingClientRect();
    return [
      (((e.clientX - r.left) * w) / r.width - margin) / size,
      (((r.bottom - e.clientY) * w) / r.height - margin) / size,
    ];
  }
  function pick(pos) {
    if (el('uvMode').value === 'point') {
      let best = 16 / size,
        q = null;
      for (const f of uv)
        for (const p of f) {
          const dist = Math.hypot(...minus(pos, p));
          if (dist < best) {
            q = p;
            best = dist;
          }
        }
      return q ? [q] : [];
    }
    const [x, y] = pos;
    return (
      uv.findLast((f) => {
        let inside = false;
        for (let i = 0, j = f.length - 1; i < f.length; j = i++) {
          const [a, b] = f[i],
            [c, d] = f[j];
          if (b > y !== d > y && x < ((c - a) * (y - b)) / (d - b) + a) inside = !inside;
        }
        return inside;
      }) ?? []
    );
  }
  canvas.onpointerdown = (e) => {
    drag = coords(e);
    if (el('uvMode').value === 'all') all();
    else {
      const hit = pick(drag);
      if (!e.shiftKey && (!hit.length || !hit.every((q) => active.has(q)))) active.clear();
      for (const p of hit)
        if (e.shiftKey && active.has(p)) active.delete(p);
        else active.add(p);
    }
    canvas.setPointerCapture(e.pointerId);
    draw();
  };
  canvas.onpointermove = (e) => {
    if (!drag) return;
    const pos = coords(e),
      d = minus(pos, drag);
    for (const q of active) {
      q[0] += d[0];
      q[1] += d[1];
    }
    drag = pos;
    draw();
  };
  canvas.onpointerup = canvas.onlostpointercapture = () => {
    drag = null;
  };
  function transform(fn) {
    if (!active.size) all();
    const c = mul([...active].reduce(plus, [0, 0]), 1 / active.size);
    for (const p of active) {
      const [x, y] = plus(c, fn(minus(p, c)));
      p[0] = x;
      p[1] = y;
    }
    draw();
  }
  el('uvMode').onchange = () => {
    active.clear();
    if (el('uvMode').value === 'all') all();
    draw();
  };
  el('uvMode').value = 'face';
  el('uvRotate').onclick = () => transform(([x, y]) => [-y, x]);
  el('uvGrow').onclick = () => transform((p) => mul(p, 1.1));
  el('uvShrink').onclick = () => transform((p) => mul(p, 1 / 1.1));
  el('uvFit').onclick = () => {
    if (!active.size) all();
    const min = [Infinity, Infinity],
      max = [-Infinity, -Infinity];
    for (const p of active)
      p.forEach((x, i) => {
        min[i] = Math.min(min[i], x);
        max[i] = Math.max(max[i], x);
      });
    const c = mul(plus(min, max), 0.5),
      s = 0.96 / Math.max(1e-9, ...minus(max, min));
    for (const p of active) {
      p[0] = 0.5 + (p[0] - c[0]) * s;
      p[1] = 0.5 + (p[1] - c[1]) * s;
    }
    draw();
  };
  el('unwrap').onclick = () => {
    uv = unwrapMesh(mesh, el('uvMethod').value);
    active.clear();
    draw();
  };
  el('uvCancel').onclick = () => dialog.close();
  el('uvSave').onclick = () => {
    if (uv.some((f) => f.some((p) => p.some((v) => !(Math.abs(v) <= 1e6))))) {
      el('uvStatus').textContent = 'Coordinates out of range, Fit first';
      return;
    }
    // UVs change neither pose nor simulation state.
    remember();
    b.uv = uv;
    start[sel].uv = copy(uv);
    panel();
    dialog.close();
  };
  dialog.showModal();
  draw();
}
