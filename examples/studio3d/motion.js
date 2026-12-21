// The editor keeps rest meshes immutable. Each animated instance owns a
// separate deformation buffer, both in WASM and in the GPU vertex stream.
const deformed = new Map();
function typedArena(words) {
  const f = new WebAssembly.Instance(new WebAssembly.Module(wasmBytes)).exports;
  const base = Math.ceil(Number(f.__heap_base.value) / 8) * 8;
  const pages = Math.ceil((base + 8 * words - f.memory.buffer.byteLength) / 65536);
  if (pages > 0) f.memory.grow(pages);
  return { f, ptr: BigInt(base), data: new Float64Array(f.memory.buffer, base, words) };
}
function slerp(a, b, t) {
  let d = dot(a, b);
  if (d < 0) {
    b = mul(b, -1);
    d = -d;
  }
  if (d > 0.9995) return norm(plus(mul(a, 1 - t), mul(b, t)));
  const angle = Math.acos(clamp(d, 0, 1));
  return mul(plus(mul(a, Math.sin((1 - t) * angle)), mul(b, Math.sin(t * angle))), 1 / Math.sin(angle));
}
function sample(keys, at) {
  if (!keys.length) return [0, 0, 0, 1];
  let right = keys.findIndex((k) => k[0] >= at);
  if (right < 0) return keys[keys.length - 1][1];
  if (!right) return keys[0][1];
  const [l, a] = keys[right - 1],
    [r, b] = keys[right];
  return slerp(a, b, (at - l) / (r - l));
}
function autoRig(n) {
  return {
    kind: 'rig',
    tracks: Array.from({ length: n }, (_, j) =>
      Array.from({ length: 9 }, (_, i) => [
        45 * i,
        quatEuler([
          12 * Math.sin((i * pi) / 2 + j * 0.4),
          4 * Math.sin((i * pi) / 2),
          (j ? 32 : 21) * Math.sin((i * pi) / 2 - j * 0.83),
        ]),
      ]),
    ),
  };
}
function rigData(b, mesh) {
  const tracks = b.fx.tracks,
    n = tracks.length;
  const arena = typedArena(16 * n + 14 * mesh.points.length),
    { f, data, ptr } = arena;
  let min = Infinity,
    max = -Infinity;
  for (const v of mesh.points) {
    min = Math.min(min, v[1]);
    max = Math.max(max, v[1]);
  }
  const pitch = Math.max(0.0001, max - min) / n;
  for (let j = 0; j < n; j++) data.set([j - 1, 0, min + pitch * j, 0], j * 16);
  mesh.points.forEach((p, i) => {
    const pos = clamp((p[1] - min) / pitch - 0.5, 0, n - 1),
      a = Math.floor(pos),
      t = pos - a;
    data.set([...p, a, Math.min(a + 1, n - 1), 0, 0, 1 - t, t, 0, 0], 16 * n + 14 * i);
  });
  const transform = (index, y) =>
    plus(
      rotate(Array.from(data.subarray(index * 16 + 8, index * 16 + 12)), [0, y, 0]),
      Array.from(data.subarray(index * 16 + 12, index * 16 + 15)),
    );
  return {
    points: mesh.points.map((v) => v.slice()),
    joints: [],
    update(frame) {
      tracks.forEach((keys, j) => data.set(sample(keys, frame), 16 * j + 4));
      if (!f.hs3_skin(ptr, BigInt(data.length), BigInt(n), BigInt(mesh.points.length)))
        throw Error('Invalid bones or skin weights');
      this.points.forEach((p, i) => {
        for (let j = 0; j < 3; j++) p[j] = data[16 * n + 14 * i + 11 + j];
      });
      this.joints = Array.from({ length: n + 1 }, (_, j) => transform(Math.min(j, n - 1), min + pitch * j));
    },
  };
}
function softData(b, m) {
  const points = m.points.map((p) => plus(b.p, rotate(b.q, p))),
    edges = new Map(),
    constraints = [];
  let highest = -Infinity;
  for (const p of points) highest = Math.max(highest, p[1]);
  const link = (a, c, compliance) => {
    if (a === c || edges.has(edgeKey(a, c))) return;
    edges.set(edgeKey(a, c), 1);
    constraints.push([a, c, -1, -1, Math.hypot(...minus(points[a], points[c])), compliance, 0]);
  };
  const soft = b.fx.soft;
  for (const face of m.faces) {
    for (const [a, c] of meshEdges(face)) link(a, c, soft);
    if (face.length === 4) {
      link(face[0], face[2], soft * 2);
      link(face[1], face[3], soft * 2);
    }
  }
  if (b.fx.kind === 'volume') {
    const c = points.push(average(points)) - 1;
    for (let i = 0; i < c; i++) link(c, i, soft * 3);
    for (const [u, v, w] of triangles(m.faces)) {
      const vol =
        dot(minus(points[u], points[c]), cross(minus(points[v], points[c]), minus(points[w], points[c]))) / 6;
      if (Math.abs(vol) > 1e-10) constraints.push([c, u, v, w, vol, soft * 0.001, 0]);
    }
  }
  const n = points.length,
    k = constraints.length;
  const spheres = objects.flatMap((o, i) => (!o.box && (!o.mass || b.fx.coupled) ? [i] : []));
  const boxes = objects.flatMap((o, i) =>
    o.box && !o.fx && !o.floor && (!o.mass || b.fx.coupled) ? [i] : [],
  );
  const tri = b.fx.surface && b.fx.diameter ? triangles(m.faces) : [];
  const boxBase = 7 + 10 * n + 7 * k + 11 * spheres.length;
  const faceBase = boxBase + 27 * boxes.length;
  const poseBase = faceBase + 10 * tri.length + 6 * n;
  const shapes = boxes.map((id) => {
    const o = objects[id];
    if (!b.fx.meshContact || !(o.mesh || o.mods?.length)) return null;
    const m = evaluateModifiers(localMesh(o), o.mods ?? []);
    return { points: m.points, tris: triangles(m.faces) };
  });
  const total = shapes.reduce((sum, shape) => sum + (shape?.tris.length ?? 0), 0);
  if (total > 500000) throw Error('Mesh collisions limited to 50 × 10,000 triangles');
  const extra = total ? 9 * boxes.length + 26 * total : 0;
  const { data, f, ptr } = typedArena(poseBase + extra);
  let offset = poseBase + 9 * boxes.length;
  shapes.forEach((shape, i) => {
    if (!shape) return;
    const body = objects[boxes[i]];
    data.set([shape.tris.length, ...body.p, ...body.q, body.mu], poseBase + 9 * i);
    for (const face of shape.tris)
      for (const index of face) {
        data.set(shape.points[index], offset);
        offset += 3;
      }
    offset += 17 * shape.tris.length;
  });
  data.set(tri.flat(), faceBase);
  if (!world.f.hs3_proxy(world.ptr, BigInt(objects.indexOf(b)), 0n)) throw Error('Could not disable duplicate collider');
  const limits = b.fx.border
    ? Math.max(...points.map((p) => Math.max(Math.abs(p[0] - b.p[0]), Math.abs(p[2] - b.p[2]))))
    : 0;
  points.forEach((p, i) => {
    const edge = b.fx.border && Math.max(Math.abs(p[0] - b.p[0]), Math.abs(p[2] - b.p[2])) >= limits - 1e-6;
    data.set([...p, 0, 0, 0, b.fx.pin && (b.fx.border ? edge : p[1] >= highest - 1e-6) ? 0 : 1], 7 + 10 * i);
  });
  constraints.forEach((e, i) => data.set(e, 7 + 10 * n + 7 * i));
  const inv = [...mul(xyz(b.q), -1), b.q[3]];
  return {
    points: m.points.map((p) => p.slice()),
    step() {
      const raw = spheres.length || boxes.length ? world.snapshot() : null,
        base = 7 + 10 * n + 7 * k;
      data.set([gravity, 0.998, 0, spheres.length, b.fx.diameter ?? 0, tri.length, boxes.length]);
      boxes.forEach((id, j) => {
        const src = 20 * id,
          off = boxBase + 27 * j;
        data.set(raw.subarray(src + 1, src + 4), off);
        data.set(raw.subarray(src + 11, src + 14), off + 3);
        data[off + 6] = raw[src + 17] ? 1 / raw[src + 17] : 0;
        data.set(raw.subarray(src + 4, src + 11), off + 7);
        data.set(raw.subarray(src + 14, src + 17), off + 14);
      });
      spheres.forEach((id, j) => {
        const src = 20 * id,
          off = base + 11 * j;
        data.set(raw.subarray(src + 1, src + 4), off);
        data.set(raw.subarray(src + 11, src + 14), off + 3);
        data[off + 6] = raw[src + 17] ? 1 / raw[src + 17] : 0;
        data[off + 7] = raw[src + 4];
      });
      const solve = total ? f.hs3_mesh_step : f.hs3_surface;
      if (!solve(ptr, BigInt(data.length), BigInt(n), BigInt(k), 120n, 8n)) throw Error('Soft body solution out of range');
      boxes.forEach((id, j) => {
        const src = 20 * id,
          off = boxBase + 27 * j;
        if (shapes[j]) {
          const prior = poseBase + j * 9;
          data.set(data.subarray(off, off + 3), prior + 1);
          data.set(data.subarray(off + 10, off + 14), prior + 4);
        }
        if (
          !raw[src + 17] ||
          [0, 1, 2].every(
            (i) => data[off + i] === raw[src + 1 + i] && data[off + 14 + i] === raw[src + 14 + i],
          )
        )
          return;
        raw.set(data.subarray(off, off + 3), src + 1);
        raw.set(data.subarray(off + 3, off + 6), src + 11);
        raw.set(data.subarray(off + 10, off + 14), src + 7);
        raw.set(data.subarray(off + 14, off + 17), src + 14);
        if (!world.f.hs3_put(world.ptr, BigInt(id), world.buf + BigInt(160 * id)))
          throw Error('Box coupling out of range');
      });
      spheres.forEach((id, j) => {
        const src = 20 * id,
          off = base + 11 * j;
        if (!raw[src + 17] || [0, 1, 2].every((i) => data[off + i] === raw[src + 1 + i])) return;
        raw.set(data.subarray(off, off + 3), src + 1);
        raw.set(data.subarray(off + 3, off + 6), src + 11);
        if (!world.f.hs3_put(world.ptr, BigInt(id), world.buf + BigInt(160 * id)))
          throw Error('Sphere coupling out of range');
      });
    },
    update() {
      this.points.forEach((_, i) => {
        const j = 7 + 10 * i;
        this.points[i] = rotate(inv, minus([data[j], data[j + 1], data[j + 2]], b.p));
      });
    },
  };
}
function resetEffects() {
  for (const d of deformed.values()) renderer.dispose(d.gpu);
  deformed.clear();
  for (const b of objects)
    if (b.fx || b.mods?.length) {
      const m = evaluateModifiers(localMesh(b), b.mods ?? []),
        tri = triangles(m.faces);
      const d = !b.fx
        ? { points: m.points, update() {} }
        : b.fx.kind === 'rig'
          ? rigData(b, m)
          : softData(b, m);
      d.faces = m.faces;
      d.tri = tri;
      const vertices = new Float32Array(18 * tri.length);
      const indices = Array.from({ length: 3 * tri.length }, (_, i) => i);
      const lines = tri.flatMap((_, i) => [3 * i, 3 * i + 1, 3 * i + 1, 3 * i + 2, 3 * i + 2, 3 * i]);
      d.model = { vertices, indices, lines };
      const slot = renderer.meshes.indexOf(null);
      d.gpu = slot < 0 ? renderer.meshes.length : slot;
      renderer.meshes[d.gpu] = renderer.makeMesh(d.model);
      d.last = -1;
      deformed.set(b, d);
    }
  updateEffects();
}
function updateEffects() {
  for (const [b, d] of deformed) {
    if (d.last === frame || (!b.fx && d.last >= 0)) continue;
    d.update(frame);
    const v = d.model.vertices;
    let j = 0;
    for (const tri of d.tri) {
      const [p, q, r] = tri.map((i) => d.points[i].map((x, k) => x / b.h[k]));
      const n = norm(cross(minus(q, p), minus(r, p)));
      for (const x of [p, q, r]) {
        v.set(x, j);
        v.set(n, j + 3);
        j += 6;
      }
    }
    const gl = renderer.gl;
    gl.bindBuffer(gl.ARRAY_BUFFER, renderer.meshes[d.gpu].vertices);
    gl.bufferSubData(gl.ARRAY_BUFFER, 0, v);
    d.last = frame;
  }
}
function motionPreset(k, a) {
  if (k === 'rotor') {
    a[0].ccd = true;
    a.push(
      box('Fast rotor', [0, 2.2, 0], [2, 0.065, 0.15], colors[3], 2, {
        spin: [0, 0, Math.PI * 120],
        bounce: 0.1,
      }),
    );
    a.push(ball('Target ball', [0, 3.73, 0], 0.19, colors[0], 3, { bounce: 0.18 }));
  }
  if (k === 'thread') {
    for (const x of [0, 1.7]) {
      const sheet = box(x ? 'Outer fabric' : 'Perforated fabric', [x, 4, 0], [1, 1, 1], x ? '#eb8650' : '#51d0b1', 0, {
        fx: { kind: 'cloth', soft: 0.00001, pin: false, diameter: 0.06, meshContact: true, coupled: true },
      });
      const points = [],
        faces = [];
      for (let j = 0; j <= 8; j++)
        for (let i = 0; i <= 8; i++) {
          const id = points.push([0.14 * (i - 4), 0, 0.14 * (j - 4)]) - 1;
          if (i && j) faces.push([id - 10, id - 1, id, id - 9]);
        }
      installMesh(sheet, { points, faces });
      a.push(sheet);
    }
    a.push(
      box('Ring support', [0, 2, 0], [2.25, 0.47, 2.25], '#607cc2', 0, {
        mu: 0.6,
        mesh: registerMesh(parseObj(surfaceObj('torus'))),
      }),
    );
  }
  if (k === 'net' || k === 'cargo') {
    const points = [],
      faces = [],
      n = 16;
    for (let j = 0; j <= n; j++)
      for (let i = 0; i <= n; i++) {
        const id = points.push([0.31 * (i - n / 2), 2.1, 0.31 * (j - n / 2)]) - 1;
        if (i && j) faces.push([id - n - 2, id - 1, id, id - n - 1]);
      }
    const b = box('Elastic net', zero(), [1, 1, 1], colors[3], 0, {
      fx: { kind: 'cloth', soft: 0.000012, pin: true, border: true, diameter: 0.11, coupled: true },
    });
    installMesh(b, { points, faces });
    if (k === 'cargo') {
      b.fx.surface = true;
      a.push(
        b,
        box('Offset box', [0.23, 4.6, 0.17], [0.83, 0.49, 0.59], colors[1], 7, { q: quatEuler([10, 22, 28]) }),
      );
    } else a.push(b, ball('Falling ball', [0, 4.6, 0], 0.68, colors[0], 6));
  }
  if (k === 'workshop') workshopPreset(a);
  if (k === 'materials') materialPreset(a);
  if (k === 'bounce') {
    a[0].ccd = true;
    a.push(ball('Fast ball', [0, 1.8, 0], 0.17, colors[0], 1, { v: [600, 0, 0], bounce: 1, mu: 0 }));
    for (const x of [-3.3, 3.3])
      a.push(box('Thin wall ' + (x < 0 ? 'L' : 'R'), [x, 1.6, 0], [0.03, 1.6, 1.4], colors[3], 0, { bounce: 1 }));
  }
  if (k === 'chain') {
    a.push(ball('Anchor', [-2.5, 4.5, 0], 0.17, colors[2], 0));
    for (let i = 0; i < 7; i++)
      a.push(
        ball(
          'Pendulum ' + (i + 1),
          [-2.5 + 0.77 * (i + 1), 4.5, 0],
          i === 6 ? 0.34 : 0.2,
          i === 6 ? colors[0] : colors[3],
          1,
          { link: { to: i + 1, kind: 'distance', a: zero(), b: zero(), rest: 0.77 } },
        ),
      );
  }
  if (k === 'sculpt') a.push(box('Prototype cube', [0, 1.55, 0], [1.35, 1.35, 1.35], colors[3], 0));
  if (k === 'fabric') {
    const points = [],
      faces = [],
      w = 24,
      h = 16;
    for (let j = 0; j <= h; j++)
      for (let i = 0; i <= w; i++) {
        const id = points.push([(i - w / 2) * 0.22, 4.85 - j * 0.135, -1 + j * 0.21]) - 1;
        if (i && j) faces.push([id - w - 2, id - w - 1, id, id - 1]);
      }
    const b = box('Hanging cloth', zero(), [1, 1, 1], colors[3], 0, {
      fx: { kind: 'cloth', pin: true, soft: 0.000002 },
    });
    installMesh(b, { points, faces });
    a.push(b, ball('Collider ball', [0, 1.22, 0.95], 1.22, colors[0], 0));
  }
  if (k === 'jelly') {
    const b = box('Elastic body', [0, 4, 0], [1.5, 1.55, 1.5], colors[5], 0, {
      fx: { kind: 'volume', pin: false, soft: 0.000045 },
      q: quatEuler([17, 0, 14]),
    });
    installMesh(b, subdivide(subdivide(localMesh(b), true), true));
    a.push(b);
  }
  if (k === 'armature') {
    const points = [],
      faces = [],
      m = 20,
      h = 42;
    for (let j = 0; j <= h; j++)
      for (let i = 0; i < m; i++) {
        const t = j / h,
          theta = (i * 2 * pi) / m,
          r = (0.5 - 0.23 * t) * (0.96 + 0.09 * Math.cos(t * 12 * pi));
        points.push([r * Math.cos(theta), 5 * t, r * Math.sin(theta)]);
        const p = j * m + i,
          q = j * m + ((i + 1) % m);
        if (j) faces.push([p - m, p, q, q - m]);
      }
    faces.push(
      Array.from({ length: m }, (_, i) => i),
      Array.from({ length: m }, (_, i) => h * m + m - 1 - i),
    );
    const b = box('Flexible arm', zero(), [1, 1, 1], colors[3], 0, { fx: autoRig(5) });
    installMesh(b, { points, faces });
    a.push(b);
  }
}
let activeBone = 0;
function bindLinks() {
  let n = 0;
  for (const [i, b] of objects.entries())
    if (b.link) {
      const l = b.link;
      if (!world.joint(n++, i, l.to, l.a, l.b, l.rest)) throw Error('Invalid joint');
      if (l.kind === 'hinge' && !world.joint(n++, i, l.to, l.c, l.d, 0)) throw Error('Invalid hinge');
    }
}
function linkWorld(b, r) {
  return plus(b.p, rotate(b.q, r));
}
function addLink() {
  const b = selected(),
    to = +el('linkTarget').value,
    o = objects[to],
    kind = el('jointKind').value;
  if (!b || !o || to === sel) return;
  change(() => {
    if (kind === 'none') {
      delete b.link;
      return;
    }
    const inv = (b, p) => rotate([...mul(xyz(b.q), -1), b.q[3]], minus(p, b.p));
    const mid = mul(plus(b.p, o.p), 0.5),
      axis = plus(mid, [0, 0, 0.5]),
      distance = kind === 'distance';
    b.link = {
      kind,
      to,
      a: distance ? zero() : inv(b, mid),
      b: distance ? zero() : inv(o, mid),
      c: inv(b, axis),
      d: inv(o, axis),
      rest: distance ? Math.hypot(...minus(b.p, o.p)) : 0,
    };
  });
}
function drawGuides() {
  el('guides').replaceChildren();
  const line = (a, b, col, width) => {
    if (a[2] < 0.08 || b[2] < 0.08) return;
    guide('line', {
      x1: a[0],
      y1: a[1],
      x2: b[0],
      y2: b[1],
      stroke: col,
      'stroke-width': width,
      'stroke-linecap': 'round',
    });
  };
  for (const b of objects) {
    if (b.link) {
      const l = b.link,
        t = objects[l.to];
      const a = projectPoint(b, l.a),
        c = projectPoint(t, l.b);
      line(camera.screen(b.p), a, '#e6eff690', 2);
      line(a, c, '#b2d9de', 3);
      line(c, camera.screen(t.p), '#e6eff690', 2);
      if (l.kind === 'hinge') line(a, projectPoint(b, l.c), '#fdac5d', 5);
    }
    const joints = deformed.get(b)?.joints;
    if (b === selected() && joints) {
      const pts = joints.map((p) => projectPoint(b, p));
      for (let j = 1; j < pts.length; j++) {
        const c = j - 1 === activeBone ? '#ffb453' : '#e6feff';
        line(pts[j - 1], pts[j], '#14253599', 7);
        line(pts[j - 1], pts[j], c, 3);
      }
      for (const [cx, cy, z] of pts)
        if (z > 0.08)
          guide('circle', { cx, cy, r: 5, fill: '#192931', stroke: '#f4ffff', 'stroke-width': 2 });
    }
  }
  if (editing && selected()) drawEdit(selected());
}
function validateMotion(b, i, n) {
  const vec = (p, len, max) =>
    Array.isArray(p) && p.length === len && p.every((x) => Number.isFinite(x) && Math.abs(x) <= max);
  const l = b.link;
  if (
    l &&
    (!['socket', 'distance', 'hinge'].includes(l.kind) ||
      !Number.isInteger(l.to) ||
      l.to < 0 ||
      l.to >= n ||
      l.to === i ||
      !vec(l.a, 3, 1e6) ||
      !vec(l.b, 3, 1e6) ||
      !Number.isFinite(l.rest) ||
      l.rest < 0 ||
      l.rest > 1e6 ||
      (l.kind === 'hinge' && (!vec(l.c, 3, 1e6) || !vec(l.d, 3, 1e6))))
  )
    throw Error('Invalid joint settings');
  const fx = b.fx;
  if (!fx) return;
  if (!b.mesh || b.mass) throw Error('Deformation requires a static mesh');
  if (fx.kind === 'rig') {
    if (
      !Array.isArray(fx.tracks) ||
      fx.tracks.length < 2 ||
      fx.tracks.length > 8 ||
      !fx.tracks.every(
        (keys) =>
          Array.isArray(keys) &&
          keys.length <= 361 &&
          keys.every(
            (k, j) =>
              Array.isArray(k) &&
              Number.isInteger(k[0]) &&
              k[0] >= 0 &&
              k[0] <= 360 &&
              (!j || keys[j - 1][0] < k[0]) &&
              vec(k[1], 4, 1) &&
              Math.abs(Math.hypot(...k[1]) - 1) < 1e-5,
          ),
      )
    )
      throw Error('Invalid bone keyframe');
  } else if (
    !['volume', 'cloth'].includes(fx.kind) ||
    typeof fx.pin !== 'boolean' ||
    (fx.diameter != null &&
      (!Number.isFinite(fx.diameter) ||
        fx.diameter < 0 ||
        fx.diameter > 2 ||
        (fx.diameter > 0 && fx.diameter < 0.0001))) ||
    (fx.coupled != null && typeof fx.coupled !== 'boolean') ||
    (fx.surface != null && typeof fx.surface !== 'boolean') ||
    (fx.meshContact != null && typeof fx.meshContact !== 'boolean') ||
    (fx.border != null && typeof fx.border !== 'boolean') ||
    !Number.isFinite(fx.soft) ||
    fx.soft < 0 ||
    fx.soft > 0.001
  )
    throw Error('Invalid soft body settings');
}
function setAngles() {
  const b = selected();
  if (b?.fx?.kind !== 'rig') return;
  const angles = euler(sample(b.fx.tracks[activeBone] ?? [], frame));
  for (const [j, k] of ['angleX', 'angleY', 'angleZ'].entries())
    if (document.activeElement !== el(k)) el(k).value = +angles[j].toFixed(2);
}
function motionPanel() {
  const b = selected();
  if (!b) return;
  const fx = b.fx;
  el('ccd').checked = !!objects[0].ccd;
  el('linkTarget').replaceChildren();
  objects.forEach((o, j) => {
    if (j !== sel) el('linkTarget').add(new Option(o.name, String(j)));
  });
  el('linkTarget').value = String(b.link?.to ?? (sel === 1 && objects.length > 2 ? 2 : sel === 1 ? 0 : 1));
  el('jointKind').value = b.link?.kind ?? 'none';
  el('deform').value = fx?.kind ?? 'none';
  el('deform').disabled = !!b.mods?.length;
  el('rigOptions').hidden = fx?.kind !== 'rig';
  el('softOptions').hidden = !fx || fx.kind === 'rig';
  el('motion').disabled = !!fx;
  el('freeze').hidden = !fx;
  if (fx) {
    el('animPanel').open = true;
    if (fx.kind === 'rig') {
      el('boneCount').value = fx.tracks.length;
      activeBone = clamp(activeBone, 0, fx.tracks.length - 1);
      el('boneIndex').replaceChildren();
      fx.tracks.forEach((_, j) => el('boneIndex').add(new Option('Bones ' + (j + 1), String(j))));
      el('boneIndex').value = String(activeBone);
      el('keys').replaceChildren();
      for (const [at] of fx.tracks[activeBone]) {
        const button = document.createElement('button');
        button.textContent = at;
        button.onclick = () => seek(at);
        el('keys').append(button);
      }
      setAngles();
    } else {
      el('softness').value = fx.soft;
      el('pinTop').checked = fx.pin;
      el('selfSize').value = fx.diameter ?? 0;
      el('coupled').checked = !!fx.coupled;
      el('surfaceContact').checked = !!fx.surface;
      el('meshContact').checked = !!fx.meshContact;
    }
  }
}
function quatProduct(a, b) {
  const x = xyz(a),
    y = xyz(b);
  return norm([...plus(plus(mul(y, a[3]), mul(x, b[3])), cross(x, y)), a[3] * b[3] - dot(x, y)]);
}
function solveChain(b) {
  const joints = deformed.get(b)?.joints;
  if (!joints) return;
  const frameIndex = frame,
    target = ['goalX', 'goalY', 'goalZ'].map((id) => +el(id).value);
  const n = joints.length,
    { data, ptr, f } = typedArena(3 + 7 * n);
  data.set(target);
  joints.forEach((p, i) => data.set(p, 3 + 7 * i));
  if (!f.hs3_ik(ptr, BigInt(data.length), BigInt(n), 96n)) {
    notify('Zero-length or invalid bone chain');
    return;
  }
  const pts = joints.map((_, j) => Array.from(data.subarray(7 + 7 * j, 10 + 7 * j)));
  let parent = [0, 0, 0, 1];
  change(() => {
    b.fx.tracks.forEach((keys, i) => {
      const d = norm(minus(pts[i + 1], pts[i]));
      const q = d[1] < -1 + 1e-10 ? [1, 0, 0, 0] : norm([d[2], 0, -d[0], 1 + d[1]]);
      const local = quatProduct([...mul(xyz(parent), -1), parent[3]], q);
      parent = q;
      b.fx.tracks[i] = keys
        .filter((k) => k[0] !== frameIndex)
        .concat([[frameIndex, local]])
        .sort((a, b) => a[0] - b[0]);
    });
  });
  seek(frameIndex);
  const residual = Math.hypot(...minus(pts[n - 1], target));
  notify('End error ' + residual.toFixed(5) + ' m · Wrote ' + (n - 1) + ' keyframes');
}

function motionControls() {
  el('solveIK').onclick = () => solveChain(selected());
  el('selfSize').onchange = (e) =>
    change(() => {
      const v = +e.target.value;
      selected().fx.diameter = v > 0 ? clamp(v, 0.0001, 2) : 0;
    });
  el('coupled').onchange = (e) => change(() => (selected().fx.coupled = e.target.checked));
  el('meshContact').onchange = (e) => change(() => (selected().fx.meshContact = e.target.checked));
  el('surfaceContact').onchange = (e) =>
    change(() => {
      selected().fx.surface = e.target.checked;
      if (e.target.checked && !selected().fx.diameter) selected().fx.diameter = 0.04;
    });
  el('ccd').onchange = (e) => change(() => (objects[0].ccd = e.target.checked));
  el('jointKind').onchange = addLink;
  el('linkTarget').onchange = () => {
    if (selected().link) addLink();
  };
  el('deform').onchange = (e) => {
    const kind = e.target.value,
      b = copy(selected());
    try {
      if (kind === 'none') delete b.fx;
      else {
        if (!b.mesh) installMesh(b, localMesh(b));
        const m = assets.get(b.mesh);
        if (m.points.length > 20000) throw Error('Reduce to 20,000 vertices or fewer');
        b.fx = kind === 'rig' ? autoRig(4) : { kind, soft: 0.00001, pin: kind === 'cloth' };
        b.mass = 0;
        b.v = zero();
        b.spin = zero();
      }
      editMode(false);
      change(() => (objects[sel] = b));
    } catch (error) {
      notify(error.message);
      motionPanel();
    }
  };
  el('boneCount').onchange = (e) =>
    change(() => {
      const n = clamp(Math.round(+e.target.value), 2, 8),
        fx = selected().fx;
      fx.tracks = Array.from({ length: n }, (_, i) => fx.tracks[i] ?? []);
    });
  el('boneIndex').onchange = (e) => {
    activeBone = +e.target.value;
    motionPanel();
    dirty = true;
  };
  function key(remove) {
    const f = frame,
      q = quatEuler(['angleX', 'angleY', 'angleZ'].map((k) => +el(k).value % 360));
    const tracks = selected().fx.tracks;
    change(() => {
      const keys = tracks[activeBone].filter((k) => k[0] !== f);
      if (!remove) keys.push([f, q]);
      tracks[activeBone] = keys.sort((a, b) => a[0] - b[0]);
    });
    seek(f);
  }
  el('setKey').onclick = () => key(false);
  el('dropKey').onclick = () => key(true);
  el('softness').onchange = (e) => change(() => (selected().fx.soft = clamp(+e.target.value, 0, 0.001)));
  el('pinTop').onchange = (e) => change(() => (selected().fx.pin = e.target.checked));
  el('freeze').onclick = () => {
    const b = selected(),
      d = deformed.get(b),
      next = copy(b);
    try {
      installMesh(next, { points: d.points, faces: d.faces });
      delete next.fx;
      change(() => (objects[sel] = next));
    } catch (e) {
      notify(e.message);
    }
  };
}
