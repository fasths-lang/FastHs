// Object-local geometry. Orient closed shells by signed volume and keep
// the topology check separate from the floating point plane classifier.
function signedVolume({ points, faces }) {
  let s = 0;
  const o = points[0];
  for (const [a, b, c] of triangles(faces))
    s += dot(minus(points[a], o), cross(minus(points[b], o), minus(points[c], o)));
  return s / 6;
}
function closedShell(m) {
  const edges = new Map();
  for (const f of m.faces)
    for (const [a, b] of meshEdges(f)) {
      const key = edgeKey(a, b);
      const pair = edges.get(key) ?? [0, 0];
      pair[+(b > a)]++;
      edges.set(key, pair);
    }
  if (!edges.size || [...edges.values()].some(([i, j]) => i !== 1 || j !== 1))
    throw Error('Requires a closed, consistently oriented manifold mesh, Check for duplicate edges and holes');
  if (!(Math.abs(signedVolume(m)) > 0)) throw Error('Solid volume too small');
}
function faceNormal(p) {
  let n = zero();
  for (let j = 2; j < p.length; j++) n = plus(n, cross(minus(p[j - 1], p[0]), minus(p[j], p[0])));
  return norm(n);
}
// Homogeneous integer vertices (x,y,z,w) in a common, power-of-two grid.
// Original coordinates are rounded once. All plane signs, intersections,
// welding and collinearity decisions then use integer arithmetic.
function rationalKernel(left, right) {
  const origin = left.points[0];
  let span = 0;
  for (const m of [left, right])
    for (const p of m.points) for (let j = 0; j < 3; j++) span = Math.max(span, Math.abs(p[j] - origin[j]));
  if (!Number.isFinite(span) || !span) throw Error('Invalid Boolean input scale');
  const unit = 2 ** (Math.floor(Math.log2(span)) - 44);
  const gcd = (a, b) => {
    while (b) {
      const c = a % b;
      a = b;
      b = c;
    }
    return a < 0n ? -a : a;
  };
  const reduce = (p) => {
    const g = p.reduce(gcd, 0n);
    if (!g) throw Error('Degenerate Boolean plane, Clean up the mesh first');
    return p.map((x) => x / g);
  };
  const delta = (p, q) => [0, 1, 2].map((k) => p[k] * q[3] - q[k] * p[3]);
  const side = (n, p) => n[0] * p[0] + n[1] * p[1] + n[2] * p[2] + n[3] * p[3];
  const plane = (f) => {
    const a = f[0],
      u = delta(f[1], a);
    for (let i = 2; i < f.length; i++) {
      const n = cross(u, delta(f[i], a));
      if (n.some((x) => x !== 0n)) {
        return reduce([n[0] * a[3], n[1] * a[3], n[2] * a[3], -n[0] * a[0] - n[1] * a[1] - n[2] * a[2]]);
      }
    }
    throw Error('Zero-area face on precision grid');
  };
  function polygons(mesh, flip) {
    const pts = mesh.points.map((p) => [...p.map((x, i) => BigInt(Math.round((x - origin[i]) / unit))), 1n]);
    const out = [];
    for (const original of mesh.faces) {
      const face = flip ? original.slice().reverse() : original;
      const p = face.map((i) => pts[i]),
        n = plane(p);
      if (p.every((q) => side(n, q) === 0n)) {
        for (let i = 0; i < p.length; i++) {
          const a = p[i],
            b = p[(i + 1) % p.length],
            c = p[(i + 2) % p.length];
          const t = cross(delta(b, a), delta(c, a));
          if (t[0] * n[0] + t[1] * n[1] + t[2] * n[2] < 0n) throw Error('Triangulate concave faces first');
        }
        out.push(p);
      } else {
        // A rotation or quantisation can make an n-gon slightly nonplanar.
        for (let i = 2; i < p.length; i++) out.push([p[0], p[i - 1], p[i]]);
      }
    }
    return out;
  }
  function intersect(a, b, da, db) {
    const p = reduce(a.map((x, k) => da * b[k] - db * x));
    return p[3] < 0n ? p.map((x) => -x) : p;
  }
  function stitch(polygons, spend) {
    const vertices = [],
      map = new Map();
    function id(p) {
      const key = p.join(',');
      if (!map.has(key)) map.set(key, vertices.push(p) - 1);
      return map.get(key);
    }
    const indexed = polygons.map((f) => f.map(id));
    const cmp = (k, i, j) => {
      const a = vertices[i],
        b = vertices[j],
        x = a[k] * b[3] - b[k] * a[3];
      return x < 0n ? -1 : x > 0n ? 1 : 0;
    };
    const order = [0, 1, 2].map((k) => vertices.map((_, i) => i).sort((i, j) => cmp(k, i, j)));
    function edge([a, b]) {
      const d = delta(vertices[b], vertices[a]);
      const abs = d.map((x) => (x < 0n ? -x : x));
      const k = abs[0] >= abs[1] && abs[0] >= abs[2] ? 0 : abs[1] >= abs[2] ? 1 : 2;
      const list = order[k],
        ascending = d[k] > 0n,
        lo = ascending ? a : b,
        hi = ascending ? b : a;
      let l = 0,
        r = list.length;
      while (l < r) {
        const mid = (l + r) >> 1;
        if (cmp(k, list[mid], lo) <= 0) l = mid + 1;
        else r = mid;
      }
      const between = [];
      for (let i = l; i < list.length && cmp(k, list[i], hi) < 0; i++) {
        spend(1);
        if (cross(d, delta(vertices[list[i]], vertices[a])).every((x) => x === 0n)) between.push(list[i]);
      }
      return [a, ...(ascending ? between : between.reverse())];
    }
    const faces = indexed.map((f) => meshEdges(f).flatMap(edge));
    const points = vertices.map((q) => origin.map((x, k) => x + (unit * Number(q[k])) / Number(q[3])));
    if (
      points.some((p) => !p.every(Number.isFinite)) ||
      new Set(points.map((p) => p.join(','))).size !== points.length
    )
      throw Error('Result exceeds display precision, Adjust the scale');
    const m = compactMesh({ points, faces });
    closedShell(m);
    return m;
  }
  return { plane, side, intersect, polygons, stitch };
}
function meshBoolean(left, right, op, precision = 'rational') {
  const kernel = precision === 'rational' ? rationalKernel(left, right) : null;
  if (!['union', 'subtract', 'intersect'].includes(op)) throw Error('Unknown Boolean operation');
  const eps = 1e-7;
  // Each node splits space into the outside (+) and inside (-) halfspaces.
  // All traversals are iterative, including highly unbalanced convex trees.
  function polygons(m) {
    closedShell(m);
    const flip = signedVolume(m) < 0;
    if (kernel) return kernel.polygons(m, flip);
    return m.faces.map((f) => {
      const p = f.map((i) => m.points[i]);
      if (flip) p.reverse();
      const n = faceNormal(p);
      if (
        !(dot(n, n) > 0.99) ||
        p.some(
          (x, i) =>
            Math.abs(dot(n, minus(x, p[0]))) > eps ||
            dot(n, cross(minus(p[(i + 1) % p.length], x), minus(p[(i + 2) % p.length], x))) < -eps,
        )
      )
        throw Error('Triangulate concave or nonplanar faces first');
      return p;
    });
  }
  let remaining = 16000000,
    fragments = 0;
  function spend(n) {
    remaining -= n;
    if (remaining < 0) throw Error('Boolean operation over budget, Simplify the model first');
  }
  function split(node, p, front, back, aligned, opposed) {
    remaining -= p.length;
    if (remaining < 0) throw Error('Too many Boolean splits, Simplify the model first');
    const d = p.map((x) => (kernel ? kernel.side(node.n, x) : dot(node.n, x) - node.w));
    const tol = kernel ? 0n : eps;
    const sides = d.map((v) => (v > tol ? 1 : v < -tol ? -1 : 0));
    if (!sides.includes(-1)) {
      if (sides.includes(1)) front.push(p);
      else {
        const q = kernel ? kernel.plane(p) : faceNormal(p);
        const n = node.n;
        (n[0] * q[0] + n[1] * q[1] + n[2] * q[2] > 0 ? aligned : opposed).push(p);
      }
      return;
    }
    if (!sides.includes(1)) {
      back.push(p);
      return;
    }
    if (++fragments > 60000) throw Error('Too many Boolean faces');
    const pos = [],
      neg = [];
    p.forEach((v, i) => {
      if (sides[i] >= 0) pos.push(v);
      if (sides[i] <= 0) neg.push(v);
      const j = (i + 1) % p.length;
      if (sides[i] * sides[j] === -1) {
        const hit = kernel
          ? kernel.intersect(v, p[j], d[i], d[j])
          : plus(v, mul(minus(p[j], v), d[i] / (d[i] - d[j])));
        pos.push(hit);
        neg.push(hit);
      }
    });
    front.push(pos);
    back.push(neg);
  }
  function build(tree, faces) {
    const todo = [[tree, faces]];
    while (todo.length) {
      const [t, list] = todo.pop();
      if (!list.length) continue;
      if (!t.n) {
        const p = list[Math.floor(list.length / 2)];
        t.n = kernel ? kernel.plane(p) : faceNormal(p);
        t.w = kernel ? 0 : dot(t.n, p[0]);
        t.faces = [];
      }
      const plus = [],
        minus = [];
      for (const p of list) split(t, p, plus, minus, t.faces, t.faces);
      if (plus.length) todo.push([(t.plus ??= {}), plus]);
      if (minus.length) todo.push([(t.minus ??= {}), minus]);
    }
    return tree;
  }
  function* nodes(tree) {
    const todo = [tree];
    while (todo.length) {
      const t = todo.pop();
      yield t;
      if (t.plus) todo.push(t.plus);
      if (t.minus) todo.push(t.minus);
    }
  }
  function invert(tree) {
    for (const t of nodes(tree)) {
      [t.plus, t.minus] = [t.minus, t.plus];
      t.n = t.n.map((x) => -x);
      t.w = -t.w;
      for (const p of t.faces) p.reverse();
    }
  }
  function clip(tree, other) {
    for (const t of nodes(tree)) {
      const todo = [[other, t.faces]];
      t.faces = [];
      while (todo.length) {
        const [o, list] = todo.pop(),
          pos = [],
          neg = [];
        for (const p of list) split(o, p, pos, neg, pos, neg);
        if (pos.length && o.plus) todo.push([o.plus, pos]);
        else for (const p of pos) t.faces.push(p);
        if (neg.length && o.minus) todo.push([o.minus, neg]);
      }
    }
  }
  const all = (t) => [...nodes(t)].flatMap((n) => n.faces);
  const a = build({}, polygons(left)),
    b = build({}, polygons(right));
  if (op !== 'union') invert(a);
  if (op === 'intersect') {
    clip(b, a);
    invert(b);
    clip(a, b);
    clip(b, a);
  } else {
    clip(a, b);
    clip(b, a);
    invert(b);
    clip(b, a);
    invert(b);
  }
  build(a, all(b));
  if (op !== 'union') invert(a);
  if (kernel) {
    const result = all(a);
    if (!result.length) throw Error('Empty Boolean result, Both objects retained');
    return kernel.stitch(result, spend);
  }
  const points = [],
    ids = new Map();
  function id(p) {
    const key = p.map((x) => Math.round(x / eps)).join(',');
    if (!ids.has(key)) ids.set(key, points.push(p) - 1);
    return ids.get(key);
  }
  const faces = all(a).map((p) => p.map(id));
  if (!faces.length) throw Error('Empty Boolean result, Both objects retained');
  // Split T junctions at coincident vertices on adjacent cut faces.
  const order = [0, 1, 2].map((k) => points.map((_, i) => i).sort((i, j) => points[i][k] - points[j][k]));
  function edge([a, b]) {
    const v = minus(points[b], points[a]),
      len2 = dot(v, v);
    const k = v.map(Math.abs).indexOf(Math.max(...v.map(Math.abs))),
      list = order[k];
    const lo = Math.min(points[a][k], points[b][k]),
      hi = Math.max(points[a][k], points[b][k]);
    let l = 0,
      r = list.length;
    while (l < r) {
      const mid = (l + r) >> 1;
      if (points[list[mid]][k] < lo) l = mid + 1;
      else r = mid;
    }
    const inside = [];
    for (let j = l; j < list.length && points[list[j]][k] <= hi; j++) {
      if (--remaining < 0) throw Error('Model too complex, Simplify it first');
      const i = list[j];
      if (i === a || i === b) continue;
      const d = minus(points[i], points[a]),
        t = dot(d, v) / len2;
      if (t > 0 && t < 1 && Math.hypot(...minus(d, mul(v, t))) < eps) inside.push([t, i]);
    }
    return [a, ...inside.sort((a, b) => a[0] - b[0]).map((x) => x[1])];
  }
  const result = compactMesh({ points, faces: faces.map((f) => meshEdges(f).flatMap(edge)) });
  closedShell(result);
  return result;
}

// Rasterise the projected triangles into YZ columns. A parity scan along X
// fills the solid; only boundary quads are emitted, with shared corner IDs.
function voxelQuads(m, resolution) {
  if (!Number.isInteger(resolution) || resolution < 4 || resolution > 40)
    throw Error('Remesh resolution must be 4 to 40');
  closedShell(m);
  const lo = [Infinity, Infinity, Infinity],
    hi = lo.map((x) => -x);
  for (const p of m.points)
    p.forEach((x, i) => {
      lo[i] = Math.min(lo[i], x);
      hi[i] = Math.max(hi[i], x);
    });
  const size = minus(hi, lo),
    step = Math.max(...size) / resolution;
  const [nx, ny, nz] = size.map((x) => Math.max(1, Math.round(x / step)));
  const delta = size.map((x, i) => x / [nx, ny, nz][i]);
  const columns = Array.from({ length: ny * nz }, () => []);
  const scaled = m.points.map((p) => p.map((x, i) => (x - lo[i]) / delta[i]));
  let budget = 10000000;
  for (const f of triangles(m.faces)) {
    const [a, b, c] = f.map((i) => scaled[i]),
      u = minus(b, a),
      v = minus(c, a);
    const det = u[1] * v[2] - u[2] * v[1];
    if (Math.abs(det) < 1e-12) continue;
    const lower = (k) => Math.max(0, Math.floor(Math.min(a[k], b[k], c[k])));
    const upper = (k) => Math.ceil(Math.max(a[k], b[k], c[k]));
    for (let z = lower(2); z < Math.min(nz, upper(2)); z++)
      for (let y = lower(1); y < Math.min(ny, upper(1)); y++) {
        if (--budget < 0) throw Error('Use a lower resolution');
        const dy = y + 0.50000031 - a[1],
          dz = z + 0.50000013 - a[2];
        const l = (dy * v[2] - dz * v[1]) / det,
          r = (dz * u[1] - dy * u[2]) / det;
        if (l >= 0 && r >= 0 && l + r <= 1) columns[y + ny * z].push(a[0] + l * u[0] + r * v[0]);
      }
  }
  const solid = new Uint8Array(nx * ny * nz);
  columns.forEach((xs, j) => {
    xs.sort((a, b) => a - b);
    const hits = xs.filter((x, i) => !i || x - xs[i - 1] > 1e-8);
    if (hits.length % 2) throw Error('Tangent or open mesh section, Adjust the resolution');
    let i = 0;
    for (let x = 0; x < nx; x++) {
      while (i < hits.length && hits[i] < x + 0.5) i++;
      solid[x + nx * j] = i % 2;
    }
  });
  const inside = ([x, y, z]) =>
    x >= 0 && x < nx && y >= 0 && y < ny && z >= 0 && z < nz && solid[x + nx * (y + ny * z)];
  const corners = new Map(),
    points = [],
    faces = [];
  function corner(p) {
    const key = p.join(',');
    if (!corners.has(key)) corners.set(key, points.push(p.map((x, i) => lo[i] + x * delta[i])) - 1);
    return corners.get(key);
  }
  for (let z = 0; z < nz; z++)
    for (let y = 0; y < ny; y++)
      for (let x = 0; x < nx; x++) {
        const cell = [x, y, z];
        if (!inside(cell)) continue;
        for (let k = 0; k < 3; k++)
          for (const sign of [-1, 1]) {
            const next = cell.slice();
            next[k] += sign;
            if (inside(next)) continue;
            const f = [
              [0, 0],
              [1, 0],
              [1, 1],
              [0, 1],
            ].map(([u, v]) => {
              const p = cell.slice();
              if (sign === 1) p[k]++;
              p[(k + 1) % 3] += u;
              p[(k + 2) % 3] += v;
              return corner(p);
            });
            faces.push(sign === 1 ? f : f.reverse());
          }
      }
  const result = compactMesh({ points, faces });
  closedShell(result);
  return result;
}
