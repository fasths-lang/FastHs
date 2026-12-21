const icons = {
  kick: 'M14 2L4 14h7l-1 8 10-12h-7z',
  cylinder: 'M4 6a8 3 0 1 0 16 0a8 3 0 1 0-16 0v12a8 3 0 0 0 16 0V6',
  torus: 'M3 12a9 7 0 1 0 18 0a9 7 0 1 0-18 0 M8 12a4 2 0 1 0 8 0a4 2 0 1 0-8 0',
  layers: 'M2 8l10-5 10 5-10 5z M2 12l10 5 10-5 M2 16l10 5 10-5',
  undo: 'M9 4L3 10l6 6 M3 10h11a6 6 0 0 1 0 12h-1',
  redo: 'M15 4l6 6-6 6 M21 10H10a6 6 0 0 0 0 12h1',
  folder: 'M3 19V5h7l2 3h9v4 M3 19h16l3-8H6z',
  save: 'M4 3h13l4 4v14H3V3h2 M8 3v6h8V3 M7 21v-8h10v8',
  down: 'M7 10l5 5 5-5',
  copy: 'M8 8h12v13H8z M4 16H3V3h12v1',
  camera: 'M3 7h4l2-3h6l2 3h4v13H3z M16 13a4 4 0 1 1-8 0 4 4 0 1 1 8 0',
  plus: 'M12 4v16M4 12h16',
  download: 'M5 15v5h14v-5M12 3v12M7 10l5 5 5-5',
  cube: 'M12 2l9 5v10l-9 5-9-5V7z M3 7l9 5 9-5 M12 12v10',
  ball: 'M21 12a9 9 0 1 1-18 0 9 9 0 1 1 18 0 M7 11q1-4 5-5',
  mesh: 'M12 2l9 5v10l-9 5-9-5V7z M3 7l9 5 9-5 M12 12v10 M3 17l9-5 9 5 M12 2v10',
  floor: 'M2 12l10-6 10 6-10 6z',
  grid: 'M3 3h18v18H3z M3 9h18 M3 15h18 M9 3v18 M15 3v18',
  focus: 'M3 9V3h6 M15 3h6v6 M21 15v6h-6 M9 21H3v-6 M15 12a3 3 0 1 1-6 0 3 3 0 1 1 6 0',
  home: 'M2 11L12 3l10 8M5 10v11h5v-7h4v7h5V10',
  select: 'M4 3l16 9-7 1 4 7-3 1-4-7-5 5z',
  move: 'M12 2v20 M2 12h20 M9 5l3-3 3 3 M9 19l3 3 3-3 M5 9l-3 3 3 3 M19 9l3 3-3 3',
  rotate: 'M4 10a8 8 0 0 1 14-4l2 3 M20 4v5h-5 M20 14a8 8 0 0 1-14 4l-2-3 M4 20v-5h5',
  scale: 'M3 13h8v8H3z M14 3h7v7 M21 3L11 13 M3 9V3h6 M21 15v6h-6',
  trash: 'M3 6h18 M9 6V3h6v3 M6 6l1 15h10l1-15 M10 10v7 M14 10v7',
  play: 'M7 4l12 8-12 8z',
  pause: 'M7 5h3v14H7z M14 5h3v14h-3z',
  first: 'M5 5v14 M19 5L9 12l10 7z',
  back: 'M18 5L8 12l10 7z M5 9v6',
  next: 'M6 5l10 7-10 7z M19 9v6',
  loop: 'M3 11V8a2 2 0 0 1 2-2h15l-3-3 M20 6l-3 3 M21 13v3a2 2 0 0 1-2 2H4l3 3 M4 18l3-3',
  timeline: 'M3 4h18v16H3z M3 10h18 M8 10v10 M13 10v10 M17 10v10 M8 4v6',
  tune: 'M3 7h4m4 0h10M3 17h10m4 0h4M11 7a2 2 0 1 1-4 0 2 2 0 1 1 4 0 M17 17a2 2 0 1 1-4 0 2 2 0 1 1 4 0',
  pen: 'M4 16L17 3l4 4L8 20l-5 1zM15 5l4 4',
  gravity: 'M12 2v14 M6 10l6 6 6-6 M3 21h18',
  right: 'M10 6l6 6-6 6',
};
function icon(k) {
  return (
    '<svg viewBox="0 0 24 24" aria-hidden="true" stroke="currentColor" stroke-linejoin="round" stroke-linecap="round" stroke-width="1.75" fill="' +
    (['play', 'pause'].includes(k) ? 'currentColor' : 'none') +
    '"><path d="' +
    icons[k] +
    '"/></svg>'
  );
}
for (const e of document.querySelectorAll('[data-icon]'))
  e.insertAdjacentHTML('afterbegin', icon(e.dataset.icon));
const colors = ['#ff642f', '#f9b23c', '#e3e6d9', '#38c4b0', '#4086ce', '#9164d4', '#444e5a'];
const ballColor = colors[0],
  zero = () => [0, 0, 0],
  copy = (x) => JSON.parse(JSON.stringify(x));
let objects = [],
  start = [],
  sel = 1,
  frame = 0,
  playing = false,
  lastTime = 0,
  lag = 0,
  speed = 1,
  looping = false;
let gravity = -9.81,
  mode = 'select',
  grid = true,
  wire = false,
  dirty = true,
  contacts = 0,
  simMs = 0;
const undo = [],
  redo = [],
  expanded = new Set();
const assets = new Map();
function registerMesh(m) {
  for (const [id, old] of assets) if (old.source === m.source) return id;
  const free = renderer.meshes.indexOf(null);
  const id = free < 0 ? renderer.meshes.length : free;
  renderer.meshes[id] = renderer.makeMesh(m);
  assets.set(id, m);
  return id;
}
function collectMeshes() {
  const live = new Set(objects.map((b) => b.mesh));
  for (const record of [...undo, ...redo]) for (const b of record.objects) live.add(b.mesh);
  for (const id of assets.keys())
    if (!live.has(id)) {
      renderer.dispose(id);
      assets.delete(id);
    }
}
function freeSpot(position, h) {
  // Project rotated half extents onto world axes before placing new objects.
  for (const b of objects)
    if (!b.floor) {
      const extent = b.box
        ? axes.map((axis) => {
            const q = [...mul(xyz(b.q), -1), b.q[3]];
            return dot(rotate(q, axis).map(Math.abs), b.h);
          })
        : b.h;
      if (
        Math.abs(position[0] - b.p[0]) < extent[0] + h[0] &&
        Math.abs(position[2] - b.p[2]) < extent[2] + h[2]
      )
        position[1] = Math.max(position[1], b.p[1] + extent[1] + h[1] + 0.08);
    }
}
function addMesh(source, name) {
  if (!room()) return;
  const m = parseObj(source);
  const position = [camera.target[0], Math.max(1, camera.target[1] + m.half[1] + 0.25), camera.target[2] + 1];
  freeSpot(position, m.half);
  const mesh = registerMesh(m);
  change(
    () =>
      (sel =
        objects.push(
          box(name.slice(0, 42) || 'Mesh', position, m.half.slice(), colors[4], 1, { mesh, uv: m.uv }),
        ) - 1),
  );
  setMode('move');
}
let world, renderer;
function box(name, p, h, color, mass = 1, other = {}) {
  return {
    name,
    box: true,
    h,
    p,
    color,
    mass,
    q: [0, 0, 0, 1],
    v: zero(),
    spin: zero(),
    mu: 0.55,
    bounce: 0.08,
    rough: 0.46,
    ...other,
  };
}
function ball(name, p, r, color, mass = 1, other = {}) {
  return box(name, p, [r, r, r], color, mass, { box: false, mu: 0.38, bounce: 0.42, rough: 0.23, ...other });
}
function preset(k) {
  const a = [
    box('Floor', [0, -0.15, 0], [45, 0.15, 45], '#434957', 0, { floor: true, rough: 1, mu: 0.72, bounce: 0 }),
  ];
  motionPreset(k, a);
  if (k === 'wall') {
    a.push(
      ball('Projectile', [-0.4, 1.16, 3.25], 1.15, ballColor, 34, {
        stripe: true,
        v: [0.6, 3.0, -14],
        bounce: 0.28,
      }),
    );
    const brick = ['#278d95', '#28afad', '#43c7b6', '#5acbbd', '#bcdacf', '#e5e5d7'];
    for (let j = 0; j < 6; j++)
      for (let i = 0; i < 8; i++) {
        const x = (i - 3.5) * 1.065;
        const c = brick[clamp(j + ((i * 17 + j * 7) % 5 === 0 ? 1 : 0) - ((i + j) % 7 === 0 ? 1 : 0), 0, 5)];
        a.push(
          box(
            'Block ' + (j * 8 + i + 1).toString().padStart(2, '0'),
            [x, 0.402 + j * 0.806, -1.63],
            [0.526, 0.4, 0.46],
            c,
            1.28,
            { group: 'Block wall', rough: 0.4, bounce: 0.09 },
          ),
        );
      }
  }
  if (k === 'domino') {
    const path = [];
    for (let i = 0; i < 15; i++) path.push([-4.6 + 0.484 * i, -2, 0]);
    for (let i = 0; i < 13; i++)
      path.push([2.66 + 2 * Math.sin((i * pi) / 13), -2 * Math.cos((i * pi) / 13), (-i * 180) / 13]);
    for (let i = 0; i < 16; i++) path.push([2.66 - 0.484 * i, 2, 180]);
    path.forEach(([x, z, ang], i) =>
      a.push(
        box('Domino ' + (i + 1), [x, 1.02, z], [0.094, 1, 0.46], colors[Math.floor(i / 7) % 6], 1, {
          q: quatEuler([0, ang, 0]),
          spin: [0, 0, i === 0 ? -4 : 0],
          group: 'Domino',
          mu: 0.68,
        }),
      ),
    );
  }
  if (k === 'tower') {
    a.push(ball('Ball', [-0.4, 2.4, 4], 0.82, ballColor, 9, { stripe: true, v: [1.6, 1, -12] }));
    for (let j = 0; j < 10; j++)
      for (let i = -1; i <= 1; i++)
        a.push(
          box(
            'Beam ' + (j * 3 + i + 2),
            [j % 2 ? 0 : i * 1.02, 0.316 + j * 0.632, j % 2 ? i * 1.02 : 0],
            [0.495, 0.315, 1.52],
            ['#efb34e', '#e9e2cc', '#46bca8'][j % 3],
            1,
            { q: quatEuler([0, 90 * (j % 2), 0]), group: 'Tower' },
          ),
        );
  }
  if (k === 'rain') {
    for (let j = 0; j < 5; j++)
      for (let i = 0; i < 9; i++)
        for (let k = 0; k < 6; k++) {
          const x = (i - 4) * 0.87,
            z = (k - 2.5) * 0.9;
          a.push(
            ball(
              'Sphere ' + a.length,
              [x + Math.sin(j + i) * 0.08, 1.2 + j * 1.12 + 0.13 * i, z],
              0.382,
              colors[(i + 2 * j + k) % 6],
              1,
              { group: 'Ball array', bounce: 0.57 },
            ),
          );
        }
  }
  return a;
}
const row = (b) => [+b.box, ...b.p, ...b.h, ...b.q, ...b.v, ...b.spin, b.mass, b.mu, b.bounce];
function selected() {
  return objects[sel];
}
function updateSim() {
  const raw = world.snapshot();
  objects.forEach((b, i) => {
    const offset = 20 * i;
    for (const [key, j] of [
      ['p', 1],
      ['q', 7],
      ['v', 11],
      ['spin', 14],
    ]) {
      for (let k = 0; k < b[key].length; k++) b[key][k] = raw[offset + j + k];
    }
  });
}
let timer;
function notify(t) {
  const n = el('notice');
  n.textContent = t;
  n.hidden = false;
  clearTimeout(timer);
  timer = setTimeout(() => (n.hidden = true), 3500);
}
function pause() {
  playing = false;
  el('play').innerHTML = icon('play');
  dirty = true;
}
function markFrame() {
  el('time').value = frame;
  el('frame').textContent = String(frame).padStart(3, '0');
  el('played').style.width = el('cursor').style.left = frame / 3.6 + '%';
  dirty = true;
}
function advance(n) {
  const then = performance.now();
  try {
    for (let i = 0; i < n; i++) {
      for (let j = 0; j < 2; j++) {
        contacts = world.step(Math.round(gravity * 1000), 10, objects[0].ccd);
        for (const d of deformed.values()) d.step?.();
      }
      frame++;
    }
  } catch (e) {
    pause();
    notify(e.message);
  }
  simMs = (performance.now() - then) / Math.max(1, n);
  updateSim();
  updateEffects();
  markFrame();
}
function resetState() {
  world.reset(start.map(row));
  objects = copy(start);
  frame = contacts = simMs = 0;
  bindLinks();
  resetEffects();
  markFrame();
}
function seek(n) {
  pause();
  const to = clamp(Math.round(n), 0, 360);
  if (to < frame || !to) resetState();
  if (to > frame) advance(to - frame);
  inspect();
}
function toggle() {
  if (editing) editMode(false);
  if (playing) {
    pause();
    inspect();
    return;
  }
  if (frame === 360) resetState();
  playing = true;
  lastTime = performance.now();
  lag = 0;
  el('play').innerHTML = icon('pause');
}
const snapshot = () => ({ objects: copy(start), sel, gravity, scene: el('preset').value });
function remember() {
  undo.push(snapshot());
  if (undo.length > 48) undo.shift();
  redo.length = 0;
}
function commit() {
  pause();
  marked = [];
  if (editing && (!selected() || selected().fx || selected().mods?.length)) editMode(false);
  start = copy(objects);
  resetState();
  collectMeshes();
  panel();
}
function restore(from, to) {
  if (!from.length) return;
  to.push(snapshot());
  const s = from.pop();
  objects = s.objects;
  sel = s.sel;
  gravity = s.gravity;
  el('preset').value = s.scene;
  commit();
}
function change(fn) {
  remember();
  fn();
  commit();
}
function setScene(k) {
  if (editing) editMode(false);
  const a = preset(k);
  if (objects.length) remember();
  objects = a;
  gravity = ['bounce', 'rotor'].includes(k) ? 0 : -9.81;
  sel = a.length > 1 ? 1 : -1;
  el('preset').value = k;
  expanded.clear();
  commit();
  home();
  if (k === 'sculpt') editMode(true);
  el('atelier').open = k === 'workshop';
  el('animPanel').open = !!selected()?.fx;
}
function home() {
  camera.target = [0, el('preset').value === 'tower' ? 2.2 : 1.32, 0];
  camera.yaw = 0.55;
  camera.pitch = 0.45;
  camera.orthographic = false;
  camera.distance = Math.max(15.8, (13.6 * el('canvas').clientHeight) / el('canvas').clientWidth);
  const scene = el('preset').value;
  if (['armature', 'fabric', 'jelly', 'chain', 'sculpt', 'bounce', 'net', 'cargo', 'rotor'].includes(scene)) {
    camera.target = [0, scene === 'sculpt' || scene === 'bounce' ? 1.55 : 2.4, 0];
    camera.distance = scene === 'sculpt' ? 7.7 : 11.6;
    if (scene !== 'sculpt') {
      camera.yaw = 0.24;
      camera.pitch = 0.18;
    }
  }
  if (scene === 'thread') {
    camera.target = [0, 2.2, 0];
    camera.distance = 8.9;
    camera.pitch = 0.42;
  }
  if (scene === 'workshop') {
    camera.target = [0, 1.47, 0];
    camera.distance = 7.7;
    camera.yaw = 0.47;
    camera.pitch = 0.34;
  }
  if (scene === 'materials') {
    camera.target = [0, 1.33, 0];
    camera.pitch = 0.355;
    camera.yaw = 0.32;
    camera.distance = 7.8;
  }
  el('perspective').innerHTML = icon('cube') + 'Perspective';
  dirty = true;
}
function focus() {
  const b = selected();
  if (!b) {
    home();
    return;
  }
  const surface = deformed.get(b);
  camera.target = surface ? linkWorld(b, average(surface.points)) : b.p.slice();
  camera.distance = Math.max(3, Math.hypot(...b.h) * 3.9);
  dirty = true;
}
function choose(i) {
  if (editing) editMode(false);
  sel = i;
  if (selected()?.group) expanded.add(selected().group);
  panel();
  el('outliner').querySelector('.active')?.scrollIntoView({ block: 'nearest' });
  dirty = true;
}
function duplicate() {
  if (!selected() || !room()) return;
  change(() => {
    const b = copy(selected());
    b.p[1] += 2 * b.h[1] + 0.12;
    b.name = (b.name + ' Copy').slice(0, 42);
    delete b.group;
    sel = objects.push(b) - 1;
  });
}
function remove() {
  if (selected())
    change(() => {
      objects.splice(sel, 1);
      for (const b of objects)
        if (b.link) {
          if (b.link.to === sel) delete b.link;
          else if (b.link.to > sel) b.link.to--;
        }
      sel = objects.length > 1 ? Math.min(sel, objects.length - 1) : -1;
    });
}
function room() {
  if (objects.length < LIMIT) return true;
  notify('Scene is full');
  return false;
}
function addObject(kind) {
  if (!room()) return;
  const p = [camera.target[0], Math.max(1, camera.target[1] + 1.25), camera.target[2] + 1];
  const item =
    kind === 0
      ? ball('Sphere', p, 0.6, colors[1])
      : kind === 1
        ? box('Cube', p, [0.62, 0.62, 0.62], colors[4])
        : box('Fixed platform', p, [2, 0.14, 1.3], colors[6], 0);
  freeSpot(p, item.h);
  change(() => {
    sel = objects.push(item) - 1;
  });
  setMode('move');
}

function outliner() {
  const root = el('outliner'),
    scroll = root.scrollTop;
  root.replaceChildren();
  const groups = new Map();
  objects.forEach((b, i) => {
    if (b.floor) return;
    const g = b.group || '';
    if (!groups.has(g)) groups.set(g, []);
    groups.get(g).push(i);
  });
  for (const [name, list] of groups) {
    if (name) {
      const head = document.createElement('button');
      head.className = 'group';
      head.innerHTML = icon(expanded.has(name) ? 'down' : 'right') + icon('layers');
      const text = document.createElement('span');
      text.textContent = name;
      head.append(text);
      const count = document.createElement('small');
      count.textContent = list.length;
      head.append(count);
      head.onclick = () => {
        if (expanded.has(name)) expanded.delete(name);
        else expanded.add(name);
        outliner();
      };
      root.append(head);
      if (!expanded.has(name)) continue;
    }
    for (const i of list) {
      const b = objects[i],
        item = document.createElement('button');
      item.className = (name ? 'child ' : '') + (i === sel ? 'active' : '');
      item.innerHTML = icon(b.box ? 'cube' : 'ball');
      const label = document.createElement('span');
      label.textContent = b.name;
      const chip = document.createElement('b');
      chip.style.backgroundColor = b.color;
      item.append(label, chip);
      item.onclick = () => choose(i);
      item.ondblclick = focus;
      root.append(item);
    }
  }
  const floor = document.createElement('button');
  floor.disabled = true;
  floor.innerHTML = icon('floor') + 'Floor<small>Static</small>';
  root.append(floor);
  root.scrollTop = scroll;
  el('count').textContent = objects.length;
}
function vector(name, key, parent) {
  const label = document.createElement('label');
  label.textContent = name;
  const vec = document.createElement('div');
  vec.className = 'vector';
  label.append(vec);
  for (let i = 0; i < 3; i++) {
    const d = document.createElement('div');
    d.innerHTML = '<span>' + 'XYZ'[i] + '</span>';
    const entry = document.createElement('input');
    entry.type = 'number';
    entry.id = key + i;
    entry.step = key === 'q' ? 1 : 0.1;
    entry.setAttribute('aria-label', name + ' ' + 'XYZ'[i]);
    entry.onchange = () => {
      const value = entry.valueAsNumber,
        b = selected();
      if (!Number.isFinite(value) || !b) {
        inspect();
        return;
      }
      change(() => {
        if (key === 'q') {
          const v = euler(b.q);
          v[i] = value % 360;
          b.q = quatEuler(v);
        } else if (key === 'h') {
          b.h[i] = clamp(value * 0.5, 0.03, 12);
          if (!b.box) b.h.fill(b.h[i]);
        } else b[key][i] = clamp(value, -1000, 1000);
      });
    };
    d.append(entry);
    vec.append(d);
  }
  el(parent).append(label);
}
function inspect() {
  setAngles();
  const b = selected();
  el('properties').hidden = !b;
  el('noSelection').hidden = !!b;
  el('selname').textContent = b ? b.name : 'Scene';
  for (const id of ['duplicate', 'remove', 'focus']) el(id).disabled = !b;
  if (!b) return;
  el('proxy').hidden = !b.mesh;
  function value(k, v) {
    if (document.activeElement !== el(k)) el(k).value = v;
  }
  value('name', b.name);
  value('color', b.color);
  el('swatch').style.backgroundColor = b.color;
  for (const key of ['p', 'q', 'h', 'v', 'spin']) {
    const vals = key === 'q' ? euler(b.q) : key === 'h' ? mul(b.h, 2) : b[key];
    vals.forEach((n, i) => value(key + i, (Math.abs(n) < 0.005 ? 0 : n).toFixed(key === 'q' ? 1 : 2)));
  }
  for (const key of ['rough', 'mu', 'bounce']) {
    value(key, b[key]);
    el(key).nextElementSibling.value = b[key].toFixed(2);
  }
  for (const item of document.querySelectorAll('.colors button'))
    item.classList.toggle('chosen', item.dataset.color === b.color);
  value('mass', b.mass);
  el('mass').disabled = !b.mass;
  value('motion', b.mass ? 'dynamic' : 'static');
  for (const input of el('velocity').querySelectorAll('input')) input.disabled = !b.mass;
}
function panel() {
  outliner();
  inspect();
  motionPanel();
  atelierPanel();
  el('gravity').value = gravity;
  el('undo').disabled = !undo.length;
  el('redo').disabled = !redo.length;
  dirty = true;
}
function fields() {
  vector('Position', 'p', 'transform');
  vector('Rotation', 'q', 'transform');
  vector('Size', 'h', 'transform');
  vector('Velocity', 'v', 'velocity');
  vector('Angular velocity', 'spin', 'velocity');
  for (const c of colors) {
    const e = document.createElement('button');
    e.style.backgroundColor = c;
    e.dataset.color = c;
    e.title = c;
    e.onclick = () => change(() => (selected().color = c));
    el('color').before(e);
  }
  for (const k of ['mu', 'rough', 'bounce']) {
    el(k).oninput = () => (el(k).nextElementSibling.value = Number(el(k).value).toFixed(2));
    el(k).onchange = () => change(() => (selected()[k] = +el(k).value));
  }
  el('name').onchange = () => change(() => (selected().name = el('name').value.trim() || 'Object'));
  el('color').onchange = () => change(() => (selected().color = el('color').value));
  el('motion').onchange = () =>
    change(() => {
      const b = selected();
      b.mass = el('motion').value === 'static' ? 0 : 1;
      if (!b.mass) {
        b.v = zero();
        b.spin = zero();
      }
    });
  el('mass').onchange = () => change(() => (selected().mass = clamp(+el('mass').value, 0.01, 10000)));
  el('gravity').onchange = () => change(() => (gravity = clamp(+el('gravity').value, -50, 50)));
  for (const input of document.querySelectorAll('aside input,aside select')) input.onfocus = pause;
  for (let i = 0; i <= 12; i++) {
    const t = document.createElement('span');
    t.textContent = i * 30;
    t.style.left = (i / 12) * 100 + '%';
    el('ruler').append(t);
  }
}
const axes = [
    [1, 0, 0],
    [0, 1, 0],
    [0, 0, 1],
  ],
  axisColors = ['#ff7473', '#6ce9a2', '#64acff'];
let axisEnds = [];
function overlay() {
  const ids = [0, 1, 2].sort((a, b) => camera.z[a] - camera.z[b]);
  el('axes').innerHTML =
    ids
      .map((i) => {
        const x = 50 + camera.x[i] * 34,
          y = 50 - camera.y[i] * 34,
          color = axisColors[i];
        return (
          '<g stroke="' +
          color +
          '"><path d="M50 50 L' +
          x +
          ' ' +
          y +
          '" stroke-width="2"/>' +
          '<circle cx="' +
          x +
          '" cy="' +
          y +
          '" r="8" fill="' +
          color +
          '"/></g>' +
          '<text x="' +
          x +
          '" y="' +
          (y + 4) +
          '" text-anchor="middle">' +
          'XYZ'[i] +
          '</text>'
        );
      })
      .join('') + '<circle cx="50" cy="50" r="3.5" fill="#ddd"/>';
  const b = selected(),
    g = el('gizmo');
  g.replaceChildren();
  axisEnds = [];
  if (!b || playing || (b.fx && mode === 'select')) return;
  const p = camera.screen(b.p);
  if (p[2] < 0.08) return;
  const svg = (name, attrs) => {
    const s = document.createElementNS('http://www.w3.org/2000/svg', name);
    for (const [k, v] of Object.entries(attrs)) s.setAttribute(k, v);
    g.append(s);
    return s;
  };
  svg('circle', { cx: p[0], cy: p[1], r: 4.3, fill: '#ffc170', stroke: '#2b1c10', 'stroke-width': 1.5 });
  if (mode === 'select' || mode === 'kick') return;
  const scale = (2 * (camera.orthographic ? camera.distance : p[2])) / (camera.h * camera.f);
  for (const i of ids) {
    const t = camera.screen(plus(b.p, mul(axes[i], scale * 76)));
    axisEnds[i] = [p, t, scale];
    const stroke = axisColors[i];
    let path = 'M' + p[0] + ' ' + p[1] + 'L' + t[0] + ' ' + t[1];
    if (mode === 'rotate') {
      path = '';
      for (let j = 0; j <= 64; j++) {
        const a = (j * pi) / 32;
        const point = plus(mul(axes[(i + 1) % 3], Math.cos(a)), mul(axes[(i + 2) % 3], Math.sin(a)));
        const r = camera.screen(plus(b.p, mul(point, scale * 69)));
        path += (j ? 'L' : 'M') + r[0] + ' ' + r[1];
      }
    }
    svg('path', { d: path, stroke, fill: 'none', 'stroke-width': 2.8 });
    if (mode !== 'rotate') {
      if (mode === 'scale') svg('rect', { x: t[0] - 5, y: t[1] - 5, width: 10, height: 10, fill: stroke });
      else svg('circle', { cx: t[0], cy: t[1], r: 5.5, fill: stroke });
    }
    svg('path', {
      d: path,
      stroke: 'transparent',
      fill: 'none',
      'stroke-width': 15,
      'stroke-linecap': 'round',
      'data-axis': i,
    });
  }
}
function setMode(m) {
  if (editing && m !== 'select') editMode(false);
  mode = m;
  // A second pointer event can arrive before the next animation frame.
  el('gizmo').replaceChildren();
  axisEnds = [];
  dirty = true;
  for (const id of ['select', 'move', 'rotate', 'scale', 'kick']) el(id).classList.toggle('active', m === id);
  el('canvas').style.cursor = m === 'kick' ? 'crosshair' : 'default';
  el('hint').textContent =
    m === 'kick' ? 'Click a dynamic body to apply impulse · Q Back to selection' : 'Drag to orbit　·　Right drag to pan　·　Scroll to zoom';
}
function pointers() {
  let active = null;
  const canvas = el('canvas'),
    container = el('viewport');
  const coords = (e) => {
    const r = canvas.getBoundingClientRect();
    return [e.clientX - r.left, e.clientY - r.top];
  };
  canvas.oncontextmenu = (e) => e.preventDefault();
  container.addEventListener('pointerdown', (e) => {
    const axis = e.target.getAttribute('data-axis');
    if (e.target !== canvas && axis === null) return;
    const [x, y] = coords(e);
    canvas.focus({ preventScroll: true });
    const [o, d] = camera.ray(x, y);
    let min = Infinity,
      hit = -1;
    if (axis === null && !editing)
      objects.forEach((b, i) => {
        if (b.floor) return;
        const t = hitDistance(b, o, d);
        if (t < min) {
          min = t;
          hit = i;
        }
      });
    const pan = e.button !== 0 || e.shiftKey;
    if (editing && pickMode === 'brush' && !pan) {
      active = { id: e.pointerId, brush: true, moved: false, x, y };
      container.setPointerCapture(e.pointerId);
      stroke(active, x, y, e.ctrlKey || e.metaKey, e.altKey);
      e.preventDefault();
      return;
    }
    if (mode === 'kick' && !pan && hit >= 0) {
      const b = objects[hit];
      if (!b.mass) {
        notify('Static colliders ignore impulses');
        return;
      }
      const point = plus(o, mul(d, min));
      if (world.impulse(hit, point, mul(d, b.mass * 9))) {
        remember();
        updateSim();
        sel = hit;
        commit();
        toggle();
      } else notify('Impulse out of range');
      return;
    }
    const edit = axis !== null || (!pan && hit >= 0 && mode !== 'select');
    if (edit) {
      pause();
      if (hit >= 0) choose(hit);
    }
    const b = selected();
    active = {
      x,
      y,
      hit,
      edit,
      pan,
      axis: axis === null ? -1 : +axis,
      id: e.pointerId,
      yaw: camera.yaw,
      pitch: camera.pitch,
      target: camera.target.slice(),
      before: b ? copy(b) : null,
      moved: false,
    };
    container.setPointerCapture(e.pointerId);
    e.preventDefault();
  });
  container.onpointermove = (e) => {
    const g = active;
    if (!g || g.id !== e.pointerId) return;
    const [x, y] = coords(e),
      dx = x - g.x,
      dy = y - g.y;
    if (!g.moved && Math.abs(dx) + Math.abs(dy) < 3) return;
    if (g.brush) {
      if (Math.abs(dx) + Math.abs(dy) >= 5) stroke(g, x, y, e.ctrlKey || e.metaKey, e.altKey);
      return;
    }
    if (g.edit && !g.moved) remember();
    g.moved = true;
    const factor = (2 * camera.distance) / (camera.f * camera.h);
    if (g.edit) {
      const b = selected(),
        s = g.before,
        i = g.axis;
      let amount = (dx - dy) * factor;
      if (i >= 0 && axisEnds[i]) {
        const [o, t, k] = axisEnds[i],
          u = t[0] - o[0],
          v = t[1] - o[1];
        amount = (76 * k * (dx * u + dy * v)) / Math.max(120, u * u + v * v);
      }
      if (mode === 'move') {
        const delta =
          i >= 0 ? mul(axes[i], amount) : mul(minus(mul(camera.x, dx), mul(camera.y, dy)), factor);
        b.p = plus(s.p, delta).map((v) => clamp(v, -1000, 1000));
      } else if (mode === 'rotate') {
        const q = euler(s.q);
        q[i >= 0 ? i : 1] += (dx - dy) * 0.65;
        b.q = quatEuler(q);
      } else if (mode === 'scale') {
        b.h = s.h.map((t, j) => (!b.box || i < 0 || i === j ? clamp(t + amount * 0.5, 0.03, 12) : t));
      }
      inspect();
    } else if (g.pan) {
      camera.target = plus(g.target, mul(minus(mul(camera.y, dy), mul(camera.x, dx)), factor));
    } else {
      camera.yaw = g.yaw - dx * 0.007;
      camera.pitch = clamp(g.pitch + dy * 0.007, -1.48, 1.48);
    }
    dirty = true;
  };
  function end(e) {
    if (!active || active.id !== e.pointerId) return;
    if (active.brush) {
      if (active.moved) commit();
      active = null;
      return;
    }
    if (active.edit && active.moved) commit();
    else if (!active.moved && !active.pan && active.axis < 0) {
      if (editing) meshPick(selected(), active.x, active.y, e.ctrlKey || e.metaKey);
      else choose(active.hit);
    }
    active = null;
  }
  container.onpointerup = container.onpointercancel = end;
  canvas.addEventListener(
    'wheel',
    (e) => {
      e.preventDefault();
      camera.distance = clamp(camera.distance * Math.exp(e.deltaY * 0.001), 0.55, 90);
      dirty = true;
    },
    { passive: false },
  );
}

function download(name, blob) {
  const url = URL.createObjectURL(blob),
    a = document.createElement('a');
  a.download = name;
  a.href = url;
  a.click();
  setTimeout(() => URL.revokeObjectURL(url), 3000);
}
function sceneData() {
  const meshes = {},
    items = objects.slice(1);
  for (const b of items) if (b.mesh) meshes[b.mesh] = assets.get(b.mesh).source;
  return { version: 1, gravity, ccd: !!objects[0].ccd, objects: items, meshes, render: renderSettings() };
}
function save() {
  download('FastHs-scene.json', new Blob([JSON.stringify(sceneData())], { type: 'application/json' }));
}
function exportObj() {
  const lines = ['# FastHs Studio 3D'];
  let v = 1,
    t = 1;
  for (const [index, b] of objects.entries()) {
    if (b.floor) continue;
    const m = currentMesh(b);
    lines.push('o object_' + index);
    for (const p of m.points) lines.push('v ' + linkWorld(b, p).map(String).join(' '));
    m.faces.forEach((f, j) => {
      const uv = b.uv?.[j];
      if (uv) for (const pair of uv) lines.push('vt ' + pair.join(' '));
      const items = f.map((i, k) => v + i + (uv ? '/' + (t + k) : ''));
      lines.push('f ' + items.join(' '));
      if (uv) t += uv.length;
    });
    v += m.points.length;
  }
  download('FastHs-frame-' + frame + '.obj', new Blob([lines.join('\n') + '\n'], { type: 'text/plain' }));
}
function importScene(data) {
  const valid = (x, a, b) => typeof x === 'number' && Number.isFinite(x) && x >= a && x <= b;
  const vector = (v, n, a, b) => Array.isArray(v) && v.length === n && v.every((x) => valid(x, a, b));
  if (
    !data ||
    data.version !== 1 ||
    !valid(data.gravity, -50, 50) ||
    !Array.isArray(data.objects) ||
    data.objects.length >= LIMIT
  )
    throw new Error('Invalid scene format or capacity');
  const a = preset('empty'),
    pending = new Map();
  a[0].ccd = data.ccd === true;
  let affected = 0;
  for (const b of data.objects) {
    if (
      !b ||
      typeof b.box !== 'boolean' ||
      typeof b.name !== 'string' ||
      !b.name.trim() ||
      typeof b.color !== 'string' ||
      !/^#[\da-f]{6}$/i.test(b.color) ||
      !vector(b.h, 3, 0.03, 12) ||
      !vector(b.p, 3, -1e6, 1e6) ||
      !vector(b.q, 4, -1, 1) ||
      Math.hypot(...b.q) < 1e-6 ||
      !vector(b.v, 3, -1e6, 1e6) ||
      !vector(b.spin, 3, -1e6, 1e6) ||
      !valid(b.mu, 0, 2) ||
      !valid(b.bounce, 0, 1) ||
      !valid(b.rough, 0, 1) ||
      !(b.mass === 0 || valid(b.mass, 0.01, 10000)) ||
      (!b.box && !b.h.every((x) => x === b.h[0]))
    )
      throw new Error('Invalid object parameters');
    if (b.mesh != null) {
      if (!b.box || !Number.isSafeInteger(b.mesh) || b.mesh < 3 || typeof data.meshes?.[b.mesh] !== 'string')
        throw new Error('Custom mesh has no geometry');
      if (!pending.has(b.mesh)) pending.set(b.mesh, parseObj(data.meshes[b.mesh]));
      if (b.fx) {
        const count = pending.get(b.mesh).points.length;
        affected += count;
        if (count > 20000 || affected > 100000) throw Error('Deformation point count out of range');
      }
    }
    validateMotion(b, a.length, data.objects.length + 1);
    if (b.graph != null) validateGraph(b.graph);
    validateAtelier(b, pending.get(b.mesh));
    a.push(
      box(b.name.slice(0, 42), b.p, b.h, b.color, b.mass, {
        fx: b.fx || undefined,
        graph: b.graph ?? undefined,
        mods: b.mods ?? undefined,
        uv: b.uv ?? undefined,
        emission: b.emission ?? 0,
        link: b.link || undefined,
        mesh: b.mesh ?? undefined,
        box: b.box,
        q: norm(b.q),
        v: b.mass ? b.v : zero(),
        spin: b.mass ? b.spin : zero(),
        mu: b.mu,
        bounce: b.bounce,
        rough: b.rough,
        stripe: !!b.stripe,
        group: typeof b.group === 'string' ? b.group.slice(0, 42) : '',
      }),
    );
  }
  for (const b of a) if (b.mesh) b.mesh = registerMesh(pending.get(b.mesh));
  remember();
  el('preset').value = 'custom';
  gravity = data.gravity;
  objects = a;
  sel = a.length > 1 ? 1 : -1;
  commit();
  el('atelier').open = !!(selected()?.mods?.length || selected()?.uv);
  home();
  restoreRenderSettings(data.render);
}
function controls() {
  meshControls();
  motionControls();
  atelierControls();
  tracerControls();
  materialControls();
  const click = (id, fn) => (el(id).onclick = fn);
  for (const m of ['move', 'rotate', 'scale', 'select', 'kick']) click(m, () => setMode(m));
  setMode('select');
  click('play', toggle);
  click('next', () => seek(frame + 1));
  click('back', () => seek(frame - 1));
  click('loop', () => el('loop').classList.toggle('active', (looping = !looping)));
  click('first', () => seek(0));
  el('time').oninput = (e) => seek(+e.target.value);
  el('speed').onchange = (e) => (speed = +e.target.value);
  click('perspective', () => {
    camera.orthographic = !camera.orthographic;
    el('perspective').innerHTML = icon('cube') + (camera.orthographic ? 'Orthographic' : 'Perspective');
    dirty = true;
  });
  click('grid', () => {
    grid = !grid;
    el('grid').classList.toggle('active', grid);
    dirty = true;
  });
  for (const id of ['solid', 'wire'])
    click(id, () => {
      wire = id === 'wire';
      el('wire').classList.toggle('active', wire);
      el('solid').classList.toggle('active', !wire);
      dirty = true;
    });
  click('focus', focus);
  click('fit', focus);
  click('home', home);
  click('duplicate', duplicate);
  click('remove', remove);
  click('undo', () => restore(undo, redo));
  click('redo', () => restore(redo, undo));
  click('add', () => {
    el('primitives').hidden = !el('primitives').hidden;
  });
  document.addEventListener('click', (e) => {
    if (!e.target.closest('#add')) el('primitives').hidden = true;
  });
  click('addBox', () => addObject(1));
  click('addSphere', () => addObject(0));
  click('addFloor', () => addObject(2));
  click('addCylinder', () => addMesh(surfaceObj('cylinder'), 'Cylinder'));
  click('addTorus', () => addMesh(surfaceObj('torus'), 'Torus'));
  click('addMesh', () => el('file').click());
  let previous = el('preset').value;
  el('preset').onchange = (e) => {
    const next = e.target.value;
    el('preset').value = previous;
    setScene(next);
    previous = next;
  };
  el('preset').onfocus = () => (previous = el('preset').value);
  click('export', () => {
    renderer.draw(objects, null, grid, wire);
    const name = 'FastHs-frame-' + frame + '.png';
    el('canvas').toBlob((blob) => {
      if (blob) download(name, blob);
    });
    dirty = true;
  });
  click('obj', exportObj);
  click('save', save);
  click('open', () => el('file').click());
  el('file').onchange = async (e) => {
    const f = e.target.files[0];
    if (!f) return;
    try {
      if (f.size > 32000000) throw new Error('Scene file too large');
      if (f.name.toLowerCase().endsWith('.obj')) addMesh(await f.text(), f.name.slice(0, -4));
      else importScene(JSON.parse(await f.text()));
    } catch (error) {
      notify(error.message);
    }
    e.target.value = '';
  };
  document.addEventListener('keydown', (e) => {
    if (document.querySelector('dialog[open]')) return;
    if (['INPUT', 'SELECT', 'TEXTAREA'].includes(e.target.tagName)) {
      if (e.key === 'Enter' || e.key === 'Escape') e.target.blur();
      return;
    }
    const k = e.key.toLowerCase(),
      cmd = e.ctrlKey || e.metaKey;
    const tools = { q: 'select', w: 'move', e: 'rotate', r: 'scale', t: 'kick' };
    if (cmd && k === 's') save();
    else if (k === 'tab') editMode(!editing);
    else if (editing && k === 'escape') editMode(false);
    else if (cmd && k === 'd') duplicate();
    else if (cmd && k === 'z' && !e.shiftKey) restore(undo, redo);
    else if (cmd && (k === 'y' || (k === 'z' && e.shiftKey))) restore(redo, undo);
    else if (!cmd && k === ' ') toggle();
    else if (!cmd && tools[k]) setMode(tools[k]);
    else if (!cmd && k === 'f') focus();
    else if (!cmd && k === 'h') home();
    else if (k === 'delete') remove();
    else if (k === 'escape') {
      el('primitives').hidden = true;
      choose(-1);
    } else return;
    e.preventDefault();
  });
  new ResizeObserver(() => (dirty = true)).observe(el('viewport'));
  document.addEventListener('visibilitychange', () => {
    if (document.hidden) pause();
  });
}
function render() {
  renderer.draw(objects, selected(), grid, wire);
  overlay();
  drawGuides();
  el('stats').textContent =
    objects.length -
    1 +
    ' Object  ·  ' +
    contacts +
    ' Contacts  ·  ' +
    (frame ? simMs.toFixed(2) + ' ms Physics' : '120 Hz');
  dirty = false;
}
function animate(t) {
  if (playing) {
    lag += clamp(t - lastTime, 0, 100) * speed * 0.06;
    lastTime = t;
    const n = Math.min(360 - frame, Math.floor(lag));
    lag -= n;
    if (n) advance(n);
    if (frame >= 360) {
      if (looping) resetState();
      else pause();
    }
    if (frame % 4 === 0 || !playing) inspect();
  }
  if (dirty) render();
  requestAnimationFrame(animate);
}
try {
  world = new RigidWorld(new WebAssembly.Instance(new WebAssembly.Module(wasmBytes)).exports, LIMIT);
  renderer = new Renderer(el('canvas'));
  fields();
  controls();
  pointers();
  setScene('wall');
  render();
  requestAnimationFrame(animate);
  document.body.dataset.ready = 'true';
} catch (e) {
  el('notice').hidden = false;
  el('notice').textContent = e.message;
  console.error(e);
}
