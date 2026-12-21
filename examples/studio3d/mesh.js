// Local geometry only. No URL fetches, material libraries or inline scripts.
// OBJ triangles and convex polygons, including relative position indices.
// The mesh is centred and scaled into a unit box. Its body carries the extents.
function parseObj(source) {
  if (typeof source !== 'string' || source.length > 10000000) throw new Error('Model file too large');
  const points = [],
    coords = [],
    uv = [],
    faces = [],
    polygons = [],
    lo = [Infinity, Infinity, Infinity],
    hi = lo.map((x) => -x);
  for (let line of source.split(/\r?\n/)) {
    line = line.split('#', 1)[0].trim();
    if (!line) continue;
    const tokens = line.split(/\s+/);
    if (tokens[0] === 'v') {
      const p = tokens.slice(1, 4).map(Number);
      if (
        p.length !== 3 ||
        !p.every((x) => Number.isFinite(x) && Math.abs(x) <= 1e7) ||
        points.length >= 150000
      )
        throw new Error('OBJ Invalid or excessive vertices');
      p.forEach((x, i) => {
        lo[i] = Math.min(lo[i], x);
        hi[i] = Math.max(hi[i], x);
      });
      points.push(p);
    } else if (tokens[0] === 'vt') {
      const p = [Number(tokens[1]), Number(tokens[2] ?? 0)];
      if (!p.every((x) => Number.isFinite(x) && Math.abs(x) <= 1e6)) throw Error('OBJ Invalid texture coordinates');
      coords.push(p);
    } else if (tokens[0] === 'f') {
      if (tokens.length < 4 || tokens.length > 1025) throw new Error('Triangulate polygons first');
      const refs = tokens.slice(1).map((s) => {
        const id = Number(s.split('/', 1)[0]);
        const n = id < 0 ? points.length + id : id - 1;
        if (!Number.isInteger(id) || !id || n < 0 || n >= points.length) throw new Error('OBJ Vertex index out of bounds');
        return n;
      });
      polygons.push(refs);
      uv.push(
        tokens.slice(1).map((s) => {
          const t = s.split('/')[1];
          if (!t) return null;
          const i = Number(t),
            index = i < 0 ? coords.length + i : i - 1;
          if (!Number.isInteger(i) || !coords[index]) throw Error('OBJ Texture coordinate index out of bounds');
          return coords[index].slice();
        }),
      );
      for (let i = 2; i < refs.length; i++) {
        if (faces.length >= 60000) throw new Error('Model limit 60,000 triangles');
        faces.push([refs[0], refs[i - 1], refs[i]]);
      }
    }
  }
  const center = mul(plus(hi, lo), 0.5),
    r = mul(minus(hi, lo), 0.5),
    max = Math.max(...r);
  if (!faces.length || !(max > 1e-9)) throw new Error('No visible triangles found');
  const metric = source.startsWith('# FastHs mesh in metres\n');
  if (metric && max > 12) throw Error('Model size out of range');
  const factor = metric ? 1 : 1.45 / max;
  const half = r.map((x) => Math.max(0.03, x * factor));
  const scaled = points.map((p) => p.map((v, i) => ((v - center[i]) * factor) / half[i]));
  const vertices = [],
    indices = [],
    lines = [];
  for (const face of faces) {
    const [a, b, c] = face.map((i) => scaled[i]);
    const n = cross(minus(b, a), minus(c, a));
    if (dot(n, n) < 1e-24) continue;
    const j = indices.length,
      v = norm(n);
    vertices.push(...a, ...v, ...b, ...v, ...c, ...v);
    indices.push(j, j + 1, j + 2);
    lines.push(j, j + 1, j + 1, j + 2, j + 2, j);
  }
  if (!indices.length) throw new Error('All faces are degenerate');
  // Mixed OBJ scenes may contain both mapped and unmapped objects.
  const mapped = uv.some((f) => f.some(Boolean)) ? uv.map((f) => f.map((pair) => pair ?? [0, 0])) : undefined;
  return { vertices, indices, lines, half, source, points: scaled, polygons, uv: mapped };
}

function surfaceObj(shape) {
  const lines = [];
  const ring = shape === 'torus',
    m = ring ? 48 : 32,
    n = ring ? 16 : 1;
  for (let i = 0; i < m; i++) {
    for (let j = 0; j < (ring ? n : 2); j++) {
      const a = (2 * Math.PI * i) / m,
        b = (2 * Math.PI * j) / n;
      const r = ring ? 1 + 0.29 * Math.cos(b) : 1;
      lines.push('v ' + [r * Math.cos(a), ring ? 0.29 * Math.sin(b) : j * 2 - 1, r * Math.sin(a)].join(' '));
    }
  }
  function vertex(i, j) {
    return 1 + (i % m) * (ring ? n : 2) + (ring ? j % n : j);
  }
  for (let i = 0; i < m; i++)
    for (let j = 0; j < n; j++) {
      lines.push('f ' + [vertex(i, j), vertex(i, j + 1), vertex(i + 1, j + 1), vertex(i + 1, j)].join(' '));
    }
  if (!ring)
    for (let j = 0; j < 2; j++) {
      const ids = Array.from({ length: m }, (_, i) => vertex(i, j));
      lines.push('f ' + (j ? ids.reverse() : ids).join(' '));
    }
  return lines.join('\n');
}
