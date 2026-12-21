// Indexed polygon topology in object space, in metres. Only a successful
// operation replaces the asset, so undo and linked copies keep their mesh.
let editing = false,
  marked = [],
  pickMode = 'face';
const meshEdges = (f) => f.map((a, i) => [a, f[(i + 1) % f.length]]);
const edgeKey = (a, b) => Math.min(a, b) + '/' + Math.max(a, b);
const average = (points) => mul(points.reduce(plus, zero()), 1 / points.length);
function triangles(faces) {
  const result = [];
  for (const f of faces) for (let i = 2; i < f.length; i++) result.push([f[0], f[i - 1], f[i]]);
  return result;
}
function serializeMesh({ points, faces }) {
  return points
    .map((p) => 'v ' + p.join(' '))
    .concat(faces.map((f) => 'f ' + f.map((i) => i + 1).join(' ')))
    .join('\n');
}
function localMesh(b, asset = assets.get(b.mesh)) {
  if (b.mesh) {
    const m = asset;
    return { points: m.points.map((p) => p.map((v, i) => v * b.h[i])), faces: copy(m.polygons) };
  }
  if (b.box) {
    const points = Array.from({ length: 8 }, (_, i) => b.h.map((h, k) => (i & (1 << k) ? h : -h)));
    return {
      points,
      faces: [
        [0, 2, 3, 1],
        [4, 5, 7, 6],
        [0, 4, 6, 2],
        [1, 3, 7, 5],
        [0, 1, 5, 4],
        [2, 6, 7, 3],
      ],
    };
  }
  const g = geometry(false),
    points = [],
    ids = new Map(),
    faces = [];
  function weld(i) {
    const p = g.vertices.slice(i * 6, i * 6 + 3).map((x) => x * b.h[0]);
    const key = p.map((x) => Math.round(x * 1e7)).join('/');
    if (!ids.has(key)) ids.set(key, points.push(p) - 1);
    return ids.get(key);
  }
  for (let j = 0; j < g.indices.length; j += 3) {
    const f = g.indices.slice(j, j + 3).map(weld);
    if (new Set(f).size < 3) continue;
    const [a, b, c] = f.map((i) => points[i]);
    if (dot(cross(minus(b, a), minus(c, a)), a) < 0) f.reverse();
    faces.push(f);
  }
  return { points, faces };
}
function compactMesh(m) {
  const ids = new Map(),
    points = [];
  if (!m.faces.length || m.faces.reduce((s, f) => s + f.length - 2, 0) > 60000)
    throw Error('Mesh must retain 1 to 60,000 triangles');
  const faces = m.faces.map((f) => {
    if (f.length < 3 || new Set(f).size !== f.length) throw Error('Operation produced duplicate vertices');
    return f.map((i) => {
      if (!ids.has(i)) ids.set(i, points.push(m.points[i]) - 1);
      return ids.get(i);
    });
  });
  return { points, faces };
}
function installMesh(b, mesh) {
  const m = compactMesh(mesh),
    low = [Infinity, Infinity, Infinity],
    high = low.map((x) => -x);
  for (const p of m.points)
    p.forEach((x, i) => {
      low[i] = Math.min(low[i], x);
      high[i] = Math.max(high[i], x);
    });
  const center = mul(plus(low, high), 0.5);
  // Preserve the true positions even when a collision half extent is clamped.
  const model = parseObj('# FastHs mesh in metres\n' + serializeMesh(m));
  b.p = plus(b.p, rotate(b.q, center));
  b.h = model.half.slice();
  b.box = true;
  b.mesh = registerMesh(model);
  delete b.uv;
  delete b.stripe;
}
function subdivide(m, curved) {
  if (m.faces.every((f) => f.length === 4)) return quadLevel(m, curved);
  return polygonLevel(m, curved);
}
function quadLevel(m, curved) {
  const n = m.points.length,
    k = m.faces.length;
  if (k > 7500) throw Error('Subdivision would exceed 60,000 triangles');
  const { data, ptr, f } = typedArena(11 * n + 55 * k);
  m.points.forEach((p, i) => data.set(p, i * 3));
  m.faces.forEach((q, i) => data.set(q, 3 * n + 4 * i));
  const count = Number(f.hs3_subdiv(ptr, BigInt(data.length), BigInt(n), BigInt(k), curved ? 1n : 0n));
  if (!count) throw Error('Invalid index or nonmanifold edge in quad mesh');
  const a = 3 * n + 4 * k,
    b = a + 3 * (n + 5 * k);
  return {
    points: Array.from({ length: count }, (_, i) => Array.from(data.subarray(a + 3 * i, a + 3 * i + 3))),
    faces: Array.from({ length: 4 * k }, (_, i) => Array.from(data.subarray(b + 4 * i, b + 4 * i + 4))),
  };
}
function polygonLevel(m, curved) {
  const { points: p, faces: f } = m,
    centers = f.map((face) => average(face.map((i) => p[i])));
  const edges = new Map(),
    around = p.map(() => []),
    incident = p.map(() => []);
  f.forEach((face, j) => {
    for (const [a, b] of meshEdges(face)) {
      const k = edgeKey(a, b);
      if (!edges.has(k)) {
        const e = { a, b, mid: average([p[a], p[b]]), faces: [] };
        edges.set(k, e);
        around[a].push(e);
        around[b].push(e);
      }
      edges.get(k).faces.push(j);
      incident[a].push(j);
    }
  });
  const points = p.map((v, i) => {
    if (!curved || !around[i].length) return v;
    const ring = around[i],
      n = ring.length,
      border = ring.filter((e) => e.faces.length === 1);
    if (ring.some((e) => e.faces.length > 2)) throw Error('Surface subdivision requires manifold edges');
    if (border.length === 2) return plus(mul(v, 0.5), mul(average(border.map((e) => e.mid)), 0.5));
    if (border.length || n < 3) return v;
    return mul(
      plus(
        plus(average(incident[i].map((j) => centers[j])), mul(average(ring.map((e) => e.mid)), 2)),
        mul(v, n - 3),
      ),
      1 / n,
    );
  });
  for (const e of edges.values()) {
    const x =
      curved && e.faces.length === 2 ? average([p[e.a], p[e.b], ...e.faces.map((j) => centers[j])]) : e.mid;
    e.id = points.push(x) - 1;
  }
  const faces = [];
  f.forEach((face, j) => {
    const mid = points.push(centers[j]) - 1;
    const e = meshEdges(face).map(([a, b]) => edges.get(edgeKey(a, b)).id);
    face.forEach((id, k) => faces.push([id, e[k], mid, e[(k + e.length - 1) % e.length]]));
  });
  return { points, faces };
}
// Follow the opposite edge across each quad until the strip closes or
// reaches a boundary. Reuse the same midpoint on both incident faces.
function loopCut({ points, faces }, edge) {
  const adj = new Map();
  faces.forEach((f, i) =>
    meshEdges(f).forEach(([a, b], j) => {
      const key = edgeKey(a, b);
      if (!adj.has(key)) adj.set(key, []);
      adj.get(key).push([i, j]);
    }),
  );
  const pending = [edge],
    cuts = new Map(),
    seen = new Map();
  while (pending.length) {
    const [a, b] = pending.pop(),
      k = edgeKey(a, b);
    if (cuts.has(k)) continue;
    if (!adj.has(k) || adj.get(k).length > 2) throw Error('Loop cut requires manifold edges');
    cuts.set(k, points.push(average([points[a], points[b]])) - 1);
    for (const [i, j] of adj.get(k)) {
      const f = faces[i];
      if (f.length !== 4) throw Error('Loop cut requires quads');
      if (seen.has(i) && seen.get(i) % 2 !== j % 2) throw Error('Loop cut intersects itself');
      seen.set(i, j);
      pending.push([f[(j + 2) % 4], f[(j + 3) % 4]]);
    }
  }
  for (const [i, j] of seen) {
    const f = faces[i],
      [a, b, c, d] = f.slice(j).concat(f.slice(0, j));
    const x = cuts.get(edgeKey(a, b)),
      y = cuts.get(edgeKey(c, d));
    faces[i] = [a, x, y, d];
    faces.push([x, b, c, y]);
  }
  return { points, faces };
}
function surfaceEdges(faces) {
  const edges = new Map();
  faces.forEach((f, i) =>
    meshEdges(f).forEach(([a, b], j) => {
      const k = edgeKey(a, b);
      if (!edges.has(k)) edges.set(k, []);
      const list = edges.get(k);
      if (list.length === 2 || list[0]?.a === a) throw Error('Repair nonmanifold edges and align face normals first');
      list.push({ a, b, i, j });
    }),
  );
  return edges.values();
}
function solidify({ points, faces }, width) {
  if (!width) throw Error('Thickness must be nonzero');
  const n = points.length,
    ns = points.map(zero);
  const walls = [];
  for (const list of surfaceEdges(faces))
    if (list.length === 1) {
      const { a, b } = list[0];
      walls.push([b, a, a + n, b + n]);
    }
  for (const f of faces) {
    const normal = meshEdges(f).reduce((s, [a, b]) => plus(s, cross(points[a], points[b])), zero());
    for (const i of f) ns[i] = plus(ns[i], normal);
  }
  const back = faces.map((f) => f.map((i) => i + n).reverse());
  const result = [...faces, ...back, ...walls];
  if (width < 0) for (const f of result) f.reverse();
  return { points: points.concat(points.map((p, i) => minus(p, mul(norm(ns[i]), width)))), faces: result };
}
// A single segment bevel of every edge. Ring links carry winding from
// incident faces so the caps do not depend on vertex numbering.
function bevel(m, amount) {
  if (amount <= 0 || amount >= 0.5) throw Error('Bevel ratio must exceed 0, and be less than 0.5');
  const points = [],
    rings = m.points.map(() => new Map());
  const inset = m.faces.map((f) =>
    f.map((a, i) => {
      const v = m.points[a],
        p = m.points[f[(i + 1) % f.length]],
        q = m.points[f[(i + f.length - 1) % f.length]];
      return points.push(plus(v, mul(plus(minus(p, v), minus(q, v)), amount))) - 1;
    }),
  );
  const faces = inset.slice();
  for (const pair of surfaceEdges(m.faces)) {
    if (pair.length !== 2) throw Error('Bevel requires a closed mesh');
    const [{ a, b, i, j }, r] = pair;
    const x = inset[i][j],
      y = inset[i][(j + 1) % inset[i].length],
      z = inset[r.i][r.j],
      t = inset[r.i][(r.j + 1) % inset[r.i].length];
    faces.push([y, x, t, z]);
    rings[a].set(t, x);
    rings[b].set(y, z);
  }
  for (const ring of rings) {
    if (!ring.size) continue;
    const f = [ring.keys().next().value];
    while (f.length < ring.size) f.push(ring.get(f[f.length - 1]));
    if (f.length < 3 || ring.get(f[f.length - 1]) !== f[0] || new Set(f).size !== f.length)
      throw Error('Open bevel path');
    faces.push(f);
  }
  return { points, faces };
}

function operate(m, mode, selection, op, t) {
  const { faces, points } = m;
  if (!Number.isFinite(t) || Math.abs(t) > 5) throw Error('Enter -5 to 5 as the edit amount');
  if (op === 'divide' || op === 'catmull') return subdivide(m, op === 'catmull');
  if (op === 'bevel') return bevel(m, t);
  if (op === 'shell') return solidify(m, t);
  if (op === 'loop') {
    if (mode !== 'edge' || selection.length !== 1) throw Error('Select a quad edge first');
    return loopCut(m, selection[0]);
  }
  if (op === 'tri') return { points, faces: triangles(faces) };
  if (op === 'mirror')
    return { points: points.map(([x, y, z]) => [-x, y, z]), faces: faces.map((f) => f.reverse()) };
  if (op === 'smooth') {
    const near = points.map(() => new Set());
    for (const f of faces)
      for (const [a, b] of meshEdges(f)) {
        near[a].add(b);
        near[b].add(a);
      }
    return {
      points: points.map((p, i) =>
        near[i].size
          ? plus(p, mul(minus(average([...near[i]].map((k) => points[k])), p), clamp(t, 0, 1)))
          : p,
      ),
      faces,
    };
  }
  if (!selection.length) throw Error('Select a mesh element in the viewport first');
  const ids = [
    ...new Set(selection.flatMap((k) => (mode === 'face' ? faces[k] : mode === 'vertex' ? [k] : k))),
  ];
  const center = average(ids.map((k) => points[k]));
  if (['x', 'y', 'z', 'scale'].includes(op)) {
    if (op === 'scale' && t <= 0) throw Error('Scale factor must be positive');
    for (const i of ids)
      points[i] =
        op === 'scale'
          ? plus(center, mul(minus(points[i], center), t))
          : plus(points[i], mul(axes['xyz'.indexOf(op)], t));
  } else if (op === 'split' && mode === 'edge') {
    for (const [a, b] of selection) {
      const id = points.push(average([points[a], points[b]])) - 1;
      for (const f of faces) {
        const i = meshEdges(f).findIndex(([c, d]) => edgeKey(a, b) === edgeKey(c, d));
        if (i >= 0) f.splice(i + 1, 0, id);
      }
    }
  } else if (op === 'weld' && mode === 'vertex' && ids.length >= 2) {
    const mid = points.push(center) - 1;
    m.faces = faces
      .map((f) => [...new Set(f.map((i) => (ids.includes(i) ? mid : i)))])
      .filter((f) => f.length >= 3);
  } else if (op === 'fill' && mode === 'vertex' && ids.length >= 3) faces.push(ids);
  else if (mode === 'face' && op === 'delete') m.faces = faces.filter((_, i) => !selection.includes(i));
  else if (mode === 'face' && op === 'flip') for (const i of selection) faces[i].reverse();
  else if (mode === 'face' && (op === 'extrude' || op === 'inset')) {
    if (t === 0 || (op === 'inset' && (t < 0 || t >= 1)))
      throw Error('Extrusion must be nonzero, Inset ratio must be between 0 and 1 exclusive');
    for (const i of selection) {
      const f = faces[i],
        poly = f.map((k) => points[k]),
        c = average(poly);
      const n = norm(
        meshEdges(f).reduce(
          (sum, [a, b]) => plus(sum, cross(minus(points[a], c), minus(points[b], c))),
          zero(),
        ),
      );
      if (!dot(n, n)) throw Error('Cannot extrude a degenerate face');
      const top = poly.map((v) => points.push(plus(v, mul(op === 'inset' ? minus(c, v) : n, t))) - 1);
      f.forEach((a, k) => {
        const j = (k + 1) % f.length;
        faces.push([a, f[j], top[j], top[k]]);
      });
      faces[i] = top;
    }
  } else throw Error('Select a matching element type, Hold Ctrl to select multiple elements in order');
  return m;
}
function projectPoint(b, p) {
  return camera.screen(plus(b.p, rotate(b.q, p)));
}
function guide(tag, attrs) {
  const s = document.createElementNS('http://www.w3.org/2000/svg', tag);
  for (const [k, v] of Object.entries(attrs)) s.setAttribute(k, v);
  el('guides').append(s);
}
function surfaceHit(b, mesh, o, d) {
  const points = mesh.points.map((p) => plus(b.p, rotate(b.q, p)));
  let best = Infinity,
    choice = -1;
  mesh.faces.forEach((f, j) => {
    const a = points[f[0]],
      s = minus(o, a);
    for (let i = 2; i < f.length; i++) {
      const u = minus(points[f[i - 1]], a),
        v = minus(points[f[i]], a),
        h = cross(d, v),
        det = dot(u, h);
      if (Math.abs(det) < 1e-10) continue;
      const r = dot(s, h) / det,
        q = cross(s, u),
        t = dot(q, v) / det,
        w = dot(q, d) / det;
      if (r >= 0 && w >= 0 && r + w <= 1 && t > 0 && t < best) {
        best = t;
        choice = j;
      }
    }
  });
  return { time: best, face: choice, points };
}
function meshPick(b, x, y, extend) {
  const mesh = localMesh(b),
    [o, d] = camera.ray(x, y);
  const { time: best, face: choice, points } = surfaceHit(b, mesh, o, d);
  if (!extend) marked = [];
  if (choice >= 0) {
    const f = mesh.faces[choice],
      hit = plus(o, mul(d, best));
    let item = choice;
    if (pickMode !== 'face') {
      let least = Infinity;
      for (const [a, b] of meshEdges(f)) {
        const v = minus(hit, points[a]),
          u = minus(points[b], points[a]);
        const t = pickMode === 'edge' ? clamp(dot(u, v) / (dot(u, u) || 1), 0, 1) : 0;
        const distance = Math.hypot(...minus(v, mul(u, t)));
        if (distance < least) {
          least = distance;
          item = pickMode === 'edge' ? [Math.min(a, b), Math.max(a, b)] : a;
        }
      }
    }
    const i = marked.findIndex((k) => String(k) === String(item));
    if (i < 0) marked.push(item);
    else marked.splice(i, 1);
  }
  dirty = true;
}
function drawEdit(b) {
  const m = localMesh(b);
  el('meshInfo').textContent = m.points.length + ' Vertices · ' + m.faces.length + ' Faces · Selected ' + marked.length;
  if (pickMode === 'brush') return;
  const project = (i) => projectPoint(b, m.points[i]);
  if (m.faces.length <= 6000) {
    const screen = m.points.map((p) => projectPoint(b, p));
    let path = '';
    for (const f of m.faces)
      if (f.every((i) => screen[i][2] > 0.08))
        path +=
          'M' +
          f
            .map((i) =>
              screen[i]
                .slice(0, 2)
                .map((v) => Math.round(v * 10) / 10)
                .join(' '),
            )
            .join('L') +
          'Z';
    guide('path', { d: path, stroke: '#a7d5e3', 'stroke-opacity': 0.28, fill: 'none', 'stroke-width': 0.8 });
  }
  for (const id of marked) {
    const ids = pickMode === 'face' ? m.faces[id] : pickMode === 'edge' ? id : [id];
    if (!ids || ids.some((i) => !m.points[i])) continue;
    const pts = ids.map(project);
    if (pts.some((p) => p[2] < 0.08)) continue;
    if (pts.length > 1)
      guide('polygon', {
        points: pts.map((p) => p.slice(0, 2).join(',')).join(' '),
        stroke: '#ffb84e',
        'stroke-width': 2,
        fill: '#ff982a55',
      });
    for (const [cx, cy] of pts) guide('circle', { cx, cy, r: 4, fill: '#ffd272', stroke: '#182029' });
  }
}
function editMode(on) {
  if (on && !selected()) {
    notify('Select an object first');
    return;
  }
  if (on && (selected().fx || selected().mods?.length)) {
    notify('Apply modifiers or convert the deformation to mesh first');
    return;
  }
  editing = on;
  marked = [];
  pause();
  setMode('select');
  el('editTools').hidden = !on;
  el('editMesh').classList.toggle('active', on);
  if (on) editHint();
}
function editHint() {
  const brush = pickMode === 'brush';
  el('brushRadius').hidden = !brush;
  el('operation').hidden = el('applyEdit').hidden = brush;
  el('amount').title = brush ? 'Strength' : 'Amount';
  el('hint').textContent = brush
    ? 'Left drag to sculpt · Ctrl Depress · Alt Smooth · Tab Exit'
    : 'Click to select · Ctrl Multi-select · Drag to orbit · Tab Exit modeling';
}
function stroke(active, x, y, invert, smooth) {
  const b = selected();
  if (!b || b.fx || !editing) return;
  let m = localMesh(b);
  const [o, d] = camera.ray(x, y);
  const hit = surfaceHit(b, m, o, d);
  if (hit.face < 0) return;
  const q = [...mul(xyz(b.q), -1), b.q[3]];
  const point = rotate(q, minus(plus(o, mul(d, hit.time)), b.p));
  const face = m.faces[hit.face],
    p = m.points;
  const normal = norm(meshEdges(face).reduce((v, [a, b]) => plus(v, cross(p[a], p[b])), zero()));
  const r = clamp(+el('brushWidth').value, 0.05, 8);
  const strength = clamp(Math.abs(+el('amount').value), 0, 1);
  if (!strength) return;
  try {
    // Give a plain primitive enough samples on the first stroke.
    if (!b.mesh && b.box) for (let i = 0; i < 4; i++) m = subdivide(m, false);
    const near = m.points.map(() => new Set());
    if (smooth)
      for (const f of m.faces)
        for (const [a, c] of meshEdges(f)) {
          near[a].add(c);
          near[c].add(a);
        }
    let changed = false;
    const points = m.points.map((v, i) => {
      const dist = Math.hypot(...minus(v, point)) / r;
      if (dist >= 1) return v;
      const weight = strength * (1 - dist * dist) ** 2;
      changed = true;
      if (smooth && near[i].size)
        return plus(v, mul(minus(average([...near[i]].map((k) => m.points[k])), v), weight));
      return plus(v, mul(normal, weight * r * (invert ? -0.22 : 0.22)));
    });
    if (!changed) return;
    const next = copy(b);
    installMesh(next, { points, faces: m.faces });
    if (!active.moved) remember();
    objects[sel] = next;
    active.moved = true;
    active.x = x;
    active.y = y;
    collectMeshes();
    dirty = true;
  } catch (e) {
    notify(e.message);
  }
}

function meshControls() {
  el('editMesh').onclick = () => editMode(!editing);
  el('component').onchange = (e) => {
    pickMode = e.target.value;
    marked = [];
    editHint();
    dirty = true;
  };
  el('applyEdit').onclick = () => {
    const b = selected();
    if (!b || !editing || b.fx) return;
    try {
      const result = operate(
        localMesh(b),
        pickMode,
        marked,
        el('operation').value,
        Number(el('amount').value),
      );
      const next = copy(b);
      installMesh(next, result);
      change(() => {
        objects[sel] = next;
        marked = [];
      });
    } catch (e) {
      notify(e.message);
    }
  };
}
