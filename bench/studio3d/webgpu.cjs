// Hardware-only comparison. A software or CPU fallback fails the run.
const { chromium } = require('playwright-core');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { pathToFileURL } = require('node:url');
const { createHash } = require('node:crypto');
const assert = require('node:assert/strict');
const file = path.resolve(process.argv[2] || 'build/studio3d/FastHs-Studio.html');
const output = path.resolve(process.argv[3] || 'build/studio3d/webgpu.json');
async function main() {
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.CHROMIUM_PATH,
    args: ['--enable-gpu', ...(process.platform === 'win32' ? ['--use-angle=d3d11'] : [])],
  });
  try {
    const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
    await page.goto(pathToFileURL(file).href);
    const result = await page.evaluate(async () => {
      setScene('workshop');
      el('addMod').click();
      el('boolApply').click();
      if (objects.length !== 5) throw Error(el('notice').textContent);
      selected().uv = unwrapMesh(currentMesh(selected()), 'box');
      selected().graph = nodePreset('tile');
      objects[2].graph = nodePreset('ore');
      objects[4].graph = nodePreset('stripe');
      camera.pitch = 0.535;
      camera.distance = 7.5;
      camera.target = [0, 1.42, 0.35];
      el('traceWidth').value = '640';
      el('traceAspect').value = 'wide';
      el('traceLight').value = '45';
      const g = renderer.gl,
        debug = g.getExtension('WEBGL_debug_renderer_info');
      const gpu = debug ? g.getParameter(debug.UNMASKED_RENDERER_WEBGL) : 'unavailable';
      const canvas = el('traceCanvas'),
        ctx = canvas.getContext('2d');
      const pixels = () => ctx.getImageData(0, 0, canvas.width, canvas.height).data;
      async function run(device, samples, level = 0) {
        el('traceEngine').value = device;
        el('traceSamples').value = samples;
        el('traceFilter').value = level;
        const t = performance.now();
        el(el('traceDialog').open ? 'traceStart' : 'traceOpen').click();
        while (el('traceStart').disabled) {
          if (performance.now() - t > 60000) throw Error('timeout');
          await new Promise((resolve) => setTimeout(resolve, 4));
        }
        const ms = performance.now() - t;
        if (!el('traceStatus').textContent.startsWith('Done') || el('traceDevice').dataset.backend !== device)
          throw Error(el('traceStatus').textContent + ' ' + el('traceDevice').textContent);
        if (el('traceDevice').dataset.filter !== (level ? device : 'off'))
          throw Error('Unexpected denoising backend');
        return { ms, image: pixels() };
      }
      const error = (x, y) => {
        let mse = 0,
          mae = 0;
        for (let i = 0; i < x.length; i++)
          if (i % 4 !== 3) {
            mse += (x[i] - y[i]) ** 2;
            mae += Math.abs(x[i] - y[i]);
          }
        return { mae: mae / (x.length * 0.75), rmse: Math.sqrt(mse / (x.length * 0.75)) };
      };
      const times = { cpu: [], gpu: [] },
        coldMs = {};
      let raw = {};
      for (let k = -1; k < 4; k++)
        for (const backend of k % 2 ? ['gpu', 'cpu'] : ['cpu', 'gpu']) {
          const { ms, image } = await run(backend, 8);
          if (k >= 0) times[backend].push(ms);
          else coldMs[backend] = ms;
          raw[backend] = image;
        }
      const reference = await run('gpu', 128);
      const filtered = await run('gpu', 8, 2);
      el('traceCompare').click();
      const denoiseInput = pixels();
      const adapter = el('traceDevice').textContent;
      const cpuFiltered = await run('cpu', 8, 2);
      const levels = [];
      for (const level of [1, 3]) {
        const clean = await run('gpu', 8, level);
        el('traceCompare').click();
        levels.push({ level, raw: error(pixels(), raw.gpu), difference: error(clean.image, raw.gpu) });
      }
      objects[2].graph = nodePreset('glass');
      const cpuGlass = await run('cpu', 8);
      const gpuGlass = await run('gpu', 8);
      const median = (xs) => {
        const a = xs.slice().sort((a, b) => a - b);
        return (a[1] + a[2]) / 2;
      };
      return {
        gpu,
        adapter,
        coldMs,
        filterParity: error(filtered.image, cpuFiltered.image),
        levels,
        glassParity: error(cpuGlass.image, gpuGlass.image),
        glassEffect: error(raw.gpu, gpuGlass.image),
        viewport: [canvas.width, canvas.height],
        spp: 8,
        primitives: traceGeometry().geometry.length / 15,
        depth: +el('traceDepth').value,
        warmups: 1,
        milliseconds: times,
        medianMs: { cpu: median(times.cpu), gpu: median(times.gpu) },
        deviceDifference: error(raw.gpu, raw.cpu),
        referenceSpp: 128,
        referenceMs: reference.ms,
        rawVsReference: error(denoiseInput, reference.image),
        filteredVsReference: error(filtered.image, reference.image),
        filterLevels: 2,
        withFilterMs: filtered.ms,
        compareToggle: error(denoiseInput, raw.gpu),
      };
    });
    result.browser = browser.version();
    result.os = os.platform() + ' ' + os.release();
    result.cpu = os.cpus()[0].model;
    result.htmlSHA256 = createHash('sha256').update(fs.readFileSync(file)).digest('hex');
    console.log(result);
    assert.ok(result.deviceDifference.mae < 6);
    assert.ok(result.filterParity.mae < 3);
    assert.ok(result.levels.every((x) => x.raw.mae === 0 && x.difference.mae > 0.01));
    assert.ok(result.glassParity.mae < 3 && result.glassEffect.mae > 0.01);
    assert.ok(result.filteredVsReference.rmse < result.rawVsReference.rmse);
    assert.equal(result.compareToggle.mae, 0);
    fs.writeFileSync(output, JSON.stringify(result, null, 2) + '\n');
  } finally {
    await browser.close();
  }
}
main().catch((e) => {
  console.error(e);
  process.exitCode = 1;
});
