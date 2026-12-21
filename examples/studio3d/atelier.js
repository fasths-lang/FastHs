// Keep the original asset and the ordered list on the scene object.
// Only bake(), a Boolean operation or remeshing replaces that asset.
const modifiers = new Map([
  ['bevel', ['Bevel', 0.12]],
  ['catmull', ['Subdivision surface', null]],
  ['divide', ['Subdivide', null]],
  ['smooth', ['Smooth', 0.4]],
  ['shell', ['Solidify', 0.08]],
  ['mirror', ['Mirror X', null]],
  ['tri', ['Triangulate', null]],
  ['twist', ['Twist °', 45]],
]);
function workshopPreset(a) {
  const cutter = registerMesh(parseObj(surfaceObj('cylinder')));
  a.push(
    box('Base · Jade', [0, 1.55, 0], [1.4, 1.4, 0.8], '#20b49e', 0, { rough: 0.48 }),
    box('Cutter · Copper', [0, 1.65, 0], [0.82, 1.3, 0.82], '#fc7537', 0, {
      mesh: cutter,
      q: quatEuler([90, 0, 0]),
    }),
    box('Plinth', [0, 0.075, 0], [1.88, 0.075, 1.18], '#8797aa', 0, {
      rough: 0.25,
      mods: [{ kind: 'bevel', value: 0.08, on: true }],
    }),
    ball('Porcelain', [-1.31, 0.56, 1.62], 0.56, '#f69c3f', 0, { rough: 0.3 }),
    ball('Chrome', [1.72, 0.38, 1.58], 0.38, '#eaeef3', 0, { rough: 0.02 }),
  );
}
function currentMesh(b) {
  const d = deformed.get(b);
  return d ? { points: d.points, faces: d.faces } : localMesh(b);
}
function evaluateModifiers(m, mods) {
  if (!Array.isArray(mods) || mods.length > 8) throw Error('Limit per object 8 modifiers');
  for (const mod of mods) {
    if (
      !mod ||
      !modifiers.has(mod.kind) ||
      typeof mod.on !== 'boolean' ||
      !Number.isFinite(mod.value) ||
      Math.abs(mod.value) > 720
    )
      throw Error('Invalid modifier settings');
    if (!mod.on) continue;
    if (mod.kind === 'twist') {
      let lo = Infinity,
        hi = -Infinity;
      for (const p of m.points) {
        lo = Math.min(lo, p[1]);
        hi = Math.max(hi, p[1]);
      }
      const rate = (mod.value * pi) / 180 / Math.max(1e-8, hi - lo);
      m.points = m.points.map(([x, y, z]) => {
        const t = (y - lo) * rate,
          c = Math.cos(t),
          s = Math.sin(t);
        return [x * c + z * s, y, z * c - x * s];
      });
    } else m = compactMesh(operate(m, 'face', [], mod.kind, mod.value));
  }
  return m;
}
function validateAtelier(b, asset) {
  if (b.emission != null && (!Number.isFinite(b.emission) || b.emission < 0 || b.emission > 100))
    throw Error('Invalid emission strength');
  if (b.mods == null && b.uv == null) return;
  if (b.fx && b.mods?.length) throw Error('Apply modifiers first, then bind animation');
  const m = evaluateModifiers(localMesh(b, asset), b.mods ?? []);
  if (
    b.uv != null &&
    (!Array.isArray(b.uv) ||
      b.uv.length !== m.faces.length ||
      !b.uv.every(
        (f, j) =>
          Array.isArray(f) &&
          f.length === m.faces[j].length &&
          f.every(
            (pair) =>
              Array.isArray(pair) &&
              pair.length === 2 &&
              pair.every((x) => Number.isFinite(x) && Math.abs(x) <= 1e6),
          ),
      ))
  )
    throw Error('UV does not match mesh corners');
}
function modifyStack(action) {
  const b = selected(),
    mods = copy(b.mods ?? []);
  try {
    if (b.fx) throw Error('Convert the current shape to a mesh first');
    action(mods);
    evaluateModifiers(localMesh(b), mods);
    change(() => {
      b.mods = mods;
      delete b.uv;
    });
  } catch (e) {
    notify(e.message);
    atelierPanel();
  }
}
function atelierPanel() {
  const b = selected();
  if (!b) return;
  const mods = b.mods ?? [],
    list = el('stack'),
    other = el('operand');
  el('emission').value = b.emission ?? 0;
  el('materialInfo').textContent = b.graph ? b.graph.nodes.length + ' nodes' : 'Base material';
  list.replaceChildren();
  other.replaceChildren();
  objects.forEach((o, i) => {
    if (i && i !== sel) other.add(new Option(o.name, i));
  });
  el('boolApply').disabled = !other.length || !!b.fx;
  el('retopo').disabled = !!b.fx;
  el('addMod').disabled = !!b.fx || mods.length >= 8;
  el('bake').hidden = !mods.length;
  el('modCount').textContent = mods.length ? mods.length + ' layers' : '';
  el('uvInfo').textContent = b.uv ? b.uv.length + ' Faces' : 'Not unwrapped';
  el('modelHelp').textContent = b.fx
    ? 'Freeze deformation to edit the mesh.'
    : 'Boolean operations and remeshing apply the current shape.Unwrap again after mesh or modifier edits UV.' +
      (mods.length ? 'Collisions still use the original shape.' : '');
  mods.forEach(({ kind, value, on }, i) => {
    const row = document.createElement('div');
    row.className = 'lineup';
    const [label, amount] = modifiers.get(kind);
    const enabled = document.createElement('input');
    enabled.type = 'checkbox';
    enabled.checked = on;
    enabled.setAttribute('aria-label', label + ' Enable');
    enabled.onchange = () => modifyStack((a) => (a[i].on = enabled.checked));
    const text = document.createElement('span');
    text.textContent = label;
    row.append(enabled, text);
    if (amount != null) {
      const param = document.createElement('input');
      param.type = 'number';
      param.step = kind === 'twist' ? 5 : 0.01;
      param.value = value;
      param.setAttribute('aria-label', label + ' Settings');
      param.onchange = () => modifyStack((a) => (a[i].value = param.valueAsNumber));
      row.append(param);
    }
    function button(title, symbol, action, disabled = false) {
      const btn = document.createElement('button');
      btn.title = title;
      btn.textContent = symbol;
      btn.disabled = disabled;
      btn.onclick = () => modifyStack(action);
      row.append(btn);
    }
    const move = (j) => (a) => a.splice(j, 0, a.splice(i, 1)[0]);
    button('Move up', '↑', move(i - 1), !i);
    button('Move down', '↓', move(i + 1), i === mods.length - 1);
    button('Remove', '×', (a) => a.splice(i, 1));
    list.append(row);
  });
}
function applyGeometry(mode) {
  const b = selected(),
    next = copy(b),
    operand = +el('operand').value;
  try {
    let m = currentMesh(b);
    if (mode === 'boolean') {
      const o = objects[operand];
      if (!o || o === b || o.floor || o.fx) throw Error('Select another frozen object');
      const tool = currentMesh(o),
        inv = [...mul(xyz(b.q), -1), b.q[3]];
      const offset = minus(o.p, b.p);
      tool.points = tool.points.map((p) => rotate(inv, plus(offset, rotate(o.q, p))));
      m = meshBoolean(m, tool, el('boolKind').value, el('precision').value);
    }
    if (mode === 'retopo') m = voxelQuads(m, el('voxels').valueAsNumber);
    installMesh(next, m);
    delete next.mods;
    if (mode === 'bake' && b.uv) next.uv = b.uv;
    change(() => {
      objects[sel] = next;
      if (mode === 'boolean') {
        objects.splice(operand, 1);
        if (operand < sel) sel--;
        for (const o of objects)
          if (o.link) {
            if (o.link.to === operand) delete o.link;
            else if (o.link.to > operand) o.link.to--;
          }
      }
    });
    notify(m.points.length + ' vertices · ' + m.faces.length + ' faces');
  } catch (e) {
    notify(e.message);
  }
}
function atelierControls() {
  for (const [kind, [name]] of modifiers) el('modKind').add(new Option(name, kind));
  el('addMod').onclick = () =>
    modifyStack((a) => {
      const kind = el('modKind').value;
      a.push({ kind, value: modifiers.get(kind)[1] ?? 0, on: true });
    });
  el('bake').onclick = () => applyGeometry('bake');
  el('retopo').onclick = () => applyGeometry('retopo');
  el('boolApply').onclick = () => applyGeometry('boolean');
  el('emission').onchange = (e) => change(() => (selected().emission = clamp(+e.target.value, 0, 100)));
  el('uvOpen').onclick = () => {
    pause();
    editUV(selected());
  };
}
