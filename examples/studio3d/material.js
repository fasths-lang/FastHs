// A topologically ordered graph. Connections can only reference preceding
// rows, so each program fits 16 colour registers on both renderers.
const nodeKinds = [
  null,
  ['Color', 0],
  ['Checker', 2],
  ['Value noise', 0],
  ['Mix', 3],
  ['Add', 2],
  ['Multiply', 2],
  ['Fresnel', 0],
  ['Stripes', 2],
  ['Value', 0],
  ['Normal', 0],
];
function linearColor(hex) {
  const n = parseInt(hex.slice(1), 16);
  return [16, 8, 0].map((s) => (((n >> s) & 255) / 255) ** 2.2);
}
function nodePreset(kind) {
  const color = (v) => ({ op: 1, color: v, inputs: [], value: 0 });
  const make = (op, value, ...inputs) => ({ op, value, inputs, color: '#ffffff' });
  if (kind === 'glass') return { nodes: [color('#bcf3ff')], outputs: [0, -1, -1, -1], ior: 1.5 };
  if (kind === 'stripe')
    return {
      nodes: [
        color('#072342'),
        color('#4afcde'),
        make(8, 24, 0, 1),
        make(9, 0),
        make(9, 0.046),
        make(8, 24, 3, 4),
        make(9, 0.35),
      ],
      outputs: [2, 6, 3, 5],
    };
  if (kind === 'ore')
    return {
      nodes: [
        color('#1d3549'),
        color('#df904f'),
        make(3, 13),
        make(3, 56),
        make(6, 0, 2, 3),
        make(4, 0, 0, 1, 4),
        make(7, 0),
        make(4, 0, 5, 1, 6),
        make(9, 0.4),
        make(6, 0, 3, 8),
      ],
      outputs: [7, 9, 2, -1],
    };
  return {
    nodes: [
      color('#40b9af'),
      color('#edf4db'),
      make(2, 14, 0, 1),
      make(3, 30),
      make(9, 0.4),
      make(6, 0, 3, 4),
      make(7, 0),
      make(4, 0, 2, 1, 6),
    ],
    outputs: [7, 5, -1, -1],
  };
}
function validateGraph(g) {
  const invalid = () => {
    throw Error('Invalid material node or link');
  };
  const ref = (j, len) => Number.isInteger(j) && j >= 0 && j < len;
  if (
    !g ||
    (g.ior != null && (!Number.isFinite(g.ior) || g.ior < 1 || g.ior > 3)) ||
    !Array.isArray(g.nodes) ||
    !g.nodes.length ||
    g.nodes.length > 16 ||
    !Array.isArray(g.outputs) ||
    g.outputs.length !== 4 ||
    !g.outputs.every((j, i) => ref(j, g.nodes.length) || (i > 0 && j === -1))
  )
    invalid();
  g.nodes.forEach((n, i) => {
    if (
      !n ||
      !Number.isInteger(n.op) ||
      !nodeKinds[n.op] ||
      !Number.isFinite(n.value) ||
      n.value < 0 ||
      n.value > 256 ||
      typeof n.color !== 'string' ||
      !/^#[0-9a-f]{6}$/i.test(n.color) ||
      !Array.isArray(n.inputs) ||
      n.inputs.length !== nodeKinds[n.op][1] ||
      !n.inputs.every((j) => ref(j, i))
    )
      invalid();
  });
}
function compileGraph(g) {
  validateGraph(g);
  const code = g.nodes.flatMap((n) => [
    n.op,
    n.inputs[0] ?? 0,
    n.inputs[1] ?? 0,
    n.inputs[2] ?? 0,
    ...linearColor(n.color),
    n.value,
  ]);
  return code.concat([0, ...g.outputs, g.ior ?? 0, 0, 0]);
}
function materialPreset(a) {
  const body = box('Glaze · Body', [0, 1.68, 0], [1.22, 1.22, 1.22], colors[3], 0);
  const m = subdivide(subdivide(subdivide(bevel(localMesh(body), 0.14), true), true), true);
  installMesh(body, m);
  // Project along the major axis and sample even, equally sized cells.
  // Matching UVs along the positive octant keep the visible corners aligned.
  body.uv = m.faces.map((f) => {
    const n = faceNormal(f.map((i) => m.points[i])).map(Math.abs),
      axis = n.indexOf(Math.max(...n));
    return f.map((i) => {
      const p = m.points[i],
        k = (axis + 1) % 3,
        l = (axis + 2) % 3;
      return [0.5 + (0.5 * p[k]) / body.h[k], 0.5 + (0.5 * p[l]) / body.h[l]];
    });
  });
  body.graph = nodePreset('tile');
  body.graph.nodes[2].value = 8;
  a.push(
    body,
    ball('Ore · Metal', [-2.28, 0.82, 0.6], 0.82, '#795d47', 0, { graph: nodePreset('ore') }),
    ball('Indigo · Neon', [2.21, 0.73, 0.68], 0.73, '#365c98', 0, { graph: nodePreset('stripe') }),
    box('Plinth', [0, 0.23, 0], [1.47, 0.23, 1.47], '#505061', 0, {
      rough: 0.18,
      mods: [{ kind: 'bevel', value: 0.09, on: true }],
    }),
    ball('Pearl', [-0.66, 0.43, 1.95], 0.43, '#f8cb72', 0, { rough: 0.09 }),
  );
}

function materialControls() {
  const dialog = el('materialDialog'),
    type = el('nodeType'),
    list = el('nodeList'),
    out = el('outputs'),
    hint = el('nodeHint');
  nodeKinds.forEach((n, i) => {
    if (n) type.add(new Option(n[0], i));
  });
  let graph;
  const preview = el('nodePreview'),
    ctx = preview.getContext('2d');
  let worker, url, timer;
  function stop() {
    clearTimeout(timer);
    worker?.terminate();
    worker = null;
    if (url) URL.revokeObjectURL(url);
    url = null;
  }
  function refresh() {
    stop();
    preview.dataset.ready = 'false';
    timer = setTimeout(() => {
      const b = selected(),
        width = preview.width,
        height = preview.height;
      const header = [
        0,
        0,
        3,
        0.43,
        0,
        0,
        0,
        0.43,
        0,
        0,
        0,
        -1,
        0,
        0.4,
        -2,
        4,
        2,
        3,
        1,
        0.94,
        0.84,
        18,
        0,
        1,
        4,
        0,
        height,
        319,
      ];
      const geometry = new Float64Array([
        1,
        0,
        0,
        0,
        1,
        0,
        0,
        0,
        0,
        0,
        ...linearColor(b.color),
        b.rough,
        b.emission ?? 0,
        0,
        -20,
        -1,
        -20,
        0,
        -1,
        20,
        20,
        -1,
        -20,
        0.06,
        0.07,
        0.09,
        1,
        0,
      ]);
      const material = new Float64Array([0, 0, 0, 0, 0, 0, 0, -1, 0, 0, 0, 0, 0, 0, ...compileGraph(graph)]);
      url = URL.createObjectURL(
        new Blob(['(' + traceWorker.toString() + ')()'], { type: 'text/javascript' }),
      );
      const w = (worker = new Worker(url));
      w.onmessage = ({ data }) => {
        if (w !== worker) return;
        if (data.error) {
          hint.textContent = data.error;
          stop();
          return;
        }
        ctx.putImageData(new ImageData(data.rgba, width, height), 0, 0);
        el('previewInfo').textContent = 'Material sphere · CPU · ' + data.done + ' spp';
        if (data.done === 8) {
          preview.dataset.ready = 'true';
          stop();
        }
      };
      w.postMessage({
        bytes: wasmBytes,
        header,
        geometry,
        material,
        width,
        height,
        first: 0,
        rows: height,
        samples: 8,
      });
    }, 65);
  }
  dialog.onclose = stop;
  list.addEventListener('change', refresh);
  out.addEventListener('change', refresh);
  function connect(container, refs, j, count, label, optional = false) {
    const wrapper = document.createElement('label'),
      select = document.createElement('select');
    select.setAttribute('aria-label', label);
    if (optional) select.add(new Option('Default', -1));
    graph.nodes
      .slice(0, count)
      .forEach((node, i) => select.add(new Option(i + 1 + ' · ' + nodeKinds[node.op][0], i)));
    select.value = refs[j];
    select.onchange = () => (refs[j] = +select.value);
    wrapper.append(label, select);
    container.append(wrapper);
  }
  function draw() {
    list.replaceChildren();
    out.replaceChildren();
    const { nodes, outputs } = graph;
    el('glass').checked = !!graph.ior;
    el('ior').disabled = !graph.ior;
    el('ior').value = graph.ior ?? 1.5;
    hint.textContent = graph.ior
      ? 'Transparent medium · Base color controls transmission · Use a closed mesh with outward normals'
      : 'Choose inputs from previous nodes · Scalar inputs use the red channel · Emission multiplied by 100';
    nodes.forEach((n, i) => {
      const row = document.createElement('div'),
        title = document.createElement('strong');
      row.className = 'nodeRow';
      title.textContent = i + 1 + ' · ' + nodeKinds[n.op][0];
      row.append(title);
      n.inputs.forEach((_, j) => connect(row, n.inputs, j, i, ['A', 'B', 'Weight'][j]));
      if ([1, 2, 3, 8, 9].includes(n.op)) {
        const input = document.createElement('input');
        if (n.op === 1) {
          input.type = 'color';
          input.value = n.color;
          input.oninput = () => (n.color = input.value);
        } else {
          input.type = 'number';
          input.step = n.op === 9 ? 0.01 : 1;
          input.min = 0;
          input.max = n.op === 9 ? 1 : 256;
          input.value = n.value;
          input.onchange = () => {
            n.value = clamp(+input.value, 0, +input.max);
            input.value = n.value;
          };
        }
        input.setAttribute('aria-label', n.op === 1 ? 'Color' : n.op === 9 ? 'Value' : 'Frequency');
        row.append(input);
      }
      const remove = document.createElement('button');
      remove.textContent = '×';
      remove.title = 'Remove node';
      remove.onclick = () => {
        if (outputs.includes(i) || nodes.some((node) => node.inputs.includes(i))) {
          hint.textContent = 'This node still has output links, Reconnect them first';
          return;
        }
        nodes.splice(i, 1);
        function adjust(xs) {
          xs.forEach((k, j) => {
            if (k > i) xs[j]--;
          });
        }
        nodes.forEach((node) => adjust(node.inputs));
        adjust(outputs);
        draw();
      };
      row.append(remove);
      list.append(row);
    });
    ['Base color', 'Roughness', 'Metallic', 'Emission'].forEach((label, i) =>
      connect(out, outputs, i, nodes.length, label, i > 0),
    );
    if (graph.ior) for (const i of [1, 2]) out.children[i].querySelector('select').disabled = true;
    el('addNode').disabled = nodes.length >= 16;
    refresh();
  }
  el('glass').onchange = () => {
    if (el('glass').checked) graph.ior = 1.5;
    else delete graph.ior;
    draw();
  };
  el('ior').onchange = () => {
    graph.ior = clamp(+el('ior').value, 1, 3);
    el('ior').value = graph.ior;
    refresh();
  };
  el('editMaterial').onclick = () => {
    pause();
    graph = selected().graph ? copy(selected().graph) : nodePreset(el('materialPreset').value);
    draw();
    dialog.showModal();
  };
  el('loadMaterial').onclick = () => {
    graph = nodePreset(el('materialPreset').value);
    draw();
  };
  el('addNode').onclick = () => {
    const op = +type.value,
      count = nodeKinds[op][1];
    graph.nodes.push({
      op,
      value: op === 9 ? 0.5 : [2, 3, 8].includes(op) ? 12 : 0,
      color: selected().color,
      inputs: Array(count).fill(graph.nodes.length - 1),
    });
    draw();
    list.lastElementChild.scrollIntoView({ block: 'nearest' });
  };
  function apply(g) {
    if (g) validateGraph(g);
    remember();
    if (g) {
      selected().graph = copy(g);
      start[sel].graph = copy(g);
    } else {
      delete selected().graph;
      delete start[sel].graph;
    }
    panel();
    dialog.close();
  }
  el('saveMaterial').onclick = () => apply(graph);
  el('clearMaterial').onclick = () => apply(null);
  el('cancelMaterial').onclick = () => dialog.close();
}
