// The material table is indexed by primitive, including deformed meshes.
function traceGeometry() {
  const data = [],
    attrs = [],
    code = [],
    mapped = objects.some((b) => b.graph);
  for (const b of objects) {
    const material = [...linearColor(b.color), b.rough, b.emission ?? 0];
    const start = b.graph ? code.length / 8 : -1;
    if (b.graph) code.push(...compileGraph(b.graph));
    if (!b.box && !b.mods?.length) {
      data.push(1, ...b.p, b.h[0], 0, 0, 0, 0, 0, ...material);
      if (mapped) attrs.push(start, 0, 0, 0, 0, 0, 0);
    } else {
      const m = currentMesh(b),
        points = m.points.map((q) => linkWorld(b, q));
      const uv = b.graph ? (b.uv ?? unwrapMesh(m, 'box')) : null;
      m.faces.forEach((face, j) => {
        for (let i = 2; i < face.length; i++) {
          data.push(0, ...points[face[0]], ...points[face[i - 1]], ...points[face[i]], ...material);
          if (mapped) {
            if (uv) attrs.push(start, ...uv[j][0], ...uv[j][i - 1], ...uv[j][i]);
            else attrs.push(-1, 0, 0, 0, 0, 0, 0);
          }
        }
      });
    }
    if (data.length / 15 > 500000) throw Error('Limit per frame 50 × 10,000 primitives');
  }
  const material = new Float64Array(attrs.length + code.length);
  material.set(attrs);
  material.set(code, attrs.length);
  return { geometry: new Float64Array(data), material };
}
const traceFields = [
  'traceEngine',
  'traceFilter',
  'traceWidth',
  'traceAspect',
  'traceSamples',
  'traceDepth',
  'traceLight',
];
function renderSettings() {
  const { target, yaw, pitch, distance, orthographic } = camera;
  return {
    target,
    yaw,
    pitch,
    distance,
    orthographic,
    options: Object.fromEntries(traceFields.map((id) => [id, el(id).value])),
  };
}
function restoreRenderSettings(settings) {
  if (!settings) return;
  const { target, yaw, pitch, distance, orthographic, options } = settings;
  if (
    Array.isArray(target) &&
    target.length === 3 &&
    target.every(Number.isFinite) &&
    Number.isFinite(yaw) &&
    Number.isFinite(pitch) &&
    Math.abs(pitch) <= 1.48 &&
    Number.isFinite(distance) &&
    distance > 0.01 &&
    distance <= 1e6 &&
    typeof orthographic === 'boolean'
  ) {
    Object.assign(camera, { target: target.slice(), yaw, pitch, distance, orthographic });
    el('perspective').innerHTML = icon('cube') + (orthographic ? 'Orthographic' : 'Perspective');
  }
  for (const id of traceFields) {
    const control = el(id),
      value = options?.[id];
    if (typeof value !== 'string') continue;
    if (
      control.options
        ? [...control.options].some((o) => o.value === value)
        : value.trim() !== '' && Number.isFinite(+value) && +value >= +control.min && +value <= +control.max
    )
      control.value = value;
  }
}
function tracerControls() {
  const dialog = el('traceDialog'),
    canvas = el('traceCanvas'),
    ctx = canvas.getContext('2d');
  const status = el('traceStatus'),
    progress = el('traceProgress');
  const controls = [...traceFields, 'traceStart'];
  let workers = [],
    url,
    warm;
  function stop(message) {
    for (const worker of workers) worker.terminate();
    workers = [];
    if (url) URL.revokeObjectURL(url);
    url = null;
    for (const id of controls) el(id).disabled = false;
    el('traceStop').disabled = true;
    if (message) status.textContent = message;
  }
  function makeJob() {
    render();
    const width = +el('traceWidth').value;
    const aspect = el('traceAspect').value;
    const height = clamp(
      Math.round(width * (aspect === 'wide' ? 9 / 16 : aspect === 'square' ? 1 : camera.h / camera.w)),
      1,
      2160,
    );
    const samples = +el('traceSamples').value,
      depth = clamp(Math.round(+el('traceDepth').value), 1, 12);
    const power = clamp(+el('traceLight').value, 0, 500);
    const scale = (camera.orthographic ? camera.distance : 1) / camera.f;
    const header = [
      ...camera.eye,
      ...mul(camera.x, (width / height) * scale),
      ...mul(camera.y, scale),
      ...mul(camera.z, -1),
      +camera.orthographic,
      0.52,
      -3,
      8,
      4,
      4,
      1,
      0.94,
      0.84,
      power,
      0,
      1,
      depth,
      0,
      height,
      319,
    ];
    const { geometry, material } = traceGeometry();
    return {
      bytes: wasmBytes,
      header,
      geometry,
      material,
      width,
      height,
      first: 0,
      rows: height,
      samples,
      filter: +el('traceFilter').value,
    };
  }
  // A standalone frame contains no browser or WASM state. The native
  // renderer validates the camera and program before building its own BVH.
  el('traceExport').onclick = () => {
    try {
      const { width, height, geometry, material, samples, filter, header } = makeJob();
      const n = geometry.length / 15,
        ops = material.length ? (material.length - 7 * n) / 8 : 0;
      download(
        'FastHs-' + frame + '.fhs3',
        new Blob(
          [
            'FHS3DXR1',
            new Uint32Array([width, height, n, ops, samples, filter]),
            new Float64Array(header),
            geometry,
            material,
          ],
          { type: 'application/octet-stream' },
        ),
      );
    } catch (e) {
      notify(e.message);
    }
  };
  function run() {
    stop();
    try {
      const started = performance.now();
      const job = makeJob();
      const { width, height, geometry, samples, filter } = job,
        n = geometry.length / 15;
      const engine = el('traceEngine').value;
      const device = el('traceDevice'),
        compare = el('traceCompare');
      const label = width + ' × ' + height + ' · ';
      let raw = null,
        clean = null,
        showRaw = false;
      compare.hidden = true;
      compare.textContent = 'Original';
      compare.onclick = () => {
        showRaw = !showRaw;
        ctx.putImageData(showRaw ? raw : clean, 0, 0);
        compare.textContent = showRaw ? 'Denoised' : 'Original';
      };
      function elapsed() {
        return ((performance.now() - started) / 1000).toFixed(2) + ' s';
      }
      function finished() {
        stop('Done · ' + label + samples + ' / ' + samples + ' spp · ' + elapsed());
      }
      function launch(gpu, reason = '') {
        stop();
        const count = gpu
          ? 1
          : Math.min(height, 6, navigator.hardwareConcurrency || 2, Math.max(1, Math.floor(500000 / n)));
        canvas.width = width;
        canvas.height = height;
        el('traceStop').disabled = false;
        el('traceSave').disabled = true;
        for (const id of controls) el(id).disabled = true;
        progress.value = 0;
        device.textContent = gpu
          ? 'Requesting WebGPU Device'
          : 'CPU · ' + count + ' threads' + (reason ? ' · ' + reason.slice(0, 60) : '');
        device.dataset.backend = gpu ? 'pending' : 'cpu';
        device.dataset.filter = 'off';
        status.textContent = label + n + ' primitives';
        url = URL.createObjectURL(
          new Blob(['(' + traceWorker.toString() + ')()'], { type: 'text/javascript' }),
        );
        const counts = new Array(count).fill(0);
        const linear = filter && !gpu ? new Float32Array(width * height * 3) : null;
        function fail(msg) {
          if (gpu && engine === 'auto') launch(false, msg);
          else stop(msg);
        }
        function spawn() {
          const worker = gpu && warm ? warm : new Worker(url);
          if (gpu) warm = null;
          workers.push(worker);
          worker.onerror = (e) => {
            if (workers.includes(worker)) fail(e.message || 'Render worker failed to start');
          };
          return worker;
        }
        function filterImage() {
          raw = ctx.getImageData(0, 0, width, height);
          for (const w of workers) w.terminate();
          workers = [];
          status.textContent = label + 'Denoising · ' + elapsed();
          const worker = spawn();
          worker.onmessage = ({ data }) => {
            if (!workers.includes(worker)) return;
            if (data.error) {
              stop('Keeping original · ' + data.error);
              return;
            }
            clean = new ImageData(data.rgba, width, height);
            device.dataset.filter = 'cpu';
            ctx.putImageData(clean, 0, 0);
            compare.hidden = false;
            finished();
          };
          worker.postMessage({ ...job, linear }, [linear.buffer]);
        }
        for (let i = 0; i < count; i++) {
          const worker = spawn();
          const first = Math.floor((i * height) / count),
            rows = Math.floor(((i + 1) * height) / count) - first;
          worker.onmessage = ({ data }) => {
            if (!workers.includes(worker)) return;
            if (data.error) {
              fail(data.error);
              return;
            }
            if (data.adapter) {
              device.textContent = data.adapter;
              device.dataset.backend = 'gpu';
              return;
            }
            ctx.putImageData(new ImageData(data.rgba, width, rows), 0, first);
            if (data.linear) linear.set(data.linear, first * width * 3);
            counts[i] = data.done;
            const spp = Math.min(...counts);
            progress.value = counts.reduce((a, b) => a + b, 0) / (samples * count);
            el('traceSave').disabled = !spp;
            status.textContent = label + spp + ' / ' + samples + ' spp · ' + elapsed();
            if (spp === samples) {
              if (gpu) {
                if (filter && !data.raw) return fail('GPU Denoising requires an image');
                if (filter) {
                  raw = new ImageData(data.raw, width, height);
                  clean = new ImageData(data.rgba, width, height);
                  compare.hidden = false;
                  device.dataset.filter = 'gpu';
                  device.textContent += ' · GPU Denoise';
                }
                warm = worker;
                workers = [];
                finished();
              } else if (filter) filterImage();
              else finished();
            }
          };
          worker.postMessage({ ...job, first, rows, shader: gpu ? traceShader : null });
        }
      }
      launch(engine !== 'cpu');
    } catch (e) {
      stop(e.message);
    }
  }
  el('traceSave').onclick = () =>
    canvas.toBlob((blob) => {
      if (blob) download('FastHs-trace-' + frame + '.png', blob);
    });
  el('traceOpen').onclick = () => {
    pause();
    dialog.showModal();
    run();
  };
  el('traceStart').onclick = run;
  el('traceStop').onclick = () => stop('Stopped · ' + status.textContent);
  dialog.onclose = () => {
    stop();
    warm?.terminate();
    warm = null;
  };
  el('traceClose').onclick = () => dialog.close();
}
