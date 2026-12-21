// Persistent driver for gpu_cycles.py. One JSON line per frame.
// The worker uses the workbench's actual WASM scene builder and WGSL code.
const { chromium } = require('playwright-core');
const fs = require('node:fs');
const path = require('node:path');
const { pathToFileURL } = require('node:url');
const readline = require('node:readline');

async function main() {
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.CHROMIUM_PATH,
    args: ['--enable-gpu', ...(process.platform === 'win32' ? ['--use-angle=d3d11'] : [])],
  });
  try {
    const page = await browser.newPage();
    await page.goto(pathToFileURL(path.resolve(process.argv[2])).href);
    const input = readline.createInterface({ input: process.stdin, crlfDelay: Infinity });
    for await (const line of input) {
      const { scene, seed, dump, eye } = JSON.parse(line);
      if (scene) {
        await page.evaluate(
          ({ width, height, header, geometry, samples }) => {
            const url = URL.createObjectURL(
              new Blob(['(' + traceWorker.toString() + ')()'], { type: 'text/javascript' }),
            );
            window.engine = new Worker(url);
            URL.revokeObjectURL(url);
            window.frameJob = {
              width,
              height,
              geometry: new Float64Array(geometry),
              header,
              material: new Float64Array(),
              shader: traceShader,
              bytes: wasmBytes,
              rows: height,
              first: 0,
              samples,
              linearOnly: true,
              filter: 0,
            };
          },
          JSON.parse(fs.readFileSync(scene, 'utf8')),
        );
      }
      const result = await page.evaluate(
        ({ seed, dump, eye }) =>
          new Promise((resolve, reject) => {
            frameJob.header[0] = eye;
            frameJob.header[27] = seed;
            let adapter;
            const timer = setTimeout(() => reject(Error('GPU frame timeout')), 120000);
            engine.onerror = (e) => reject(Error(e.message));
            engine.onmessage = ({ data }) => {
              if (data.error) return reject(Error(data.error));
              if (data.adapter) {
                adapter = data.adapter;
                return;
              }
              const ms = performance.now() - start;
              clearTimeout(timer);
              if (!adapter || !data.sums || data.done !== frameJob.samples)
                return reject(Error('incomplete GPU frame'));
              let encoded = '';
              if (dump) {
                const bytes = new Uint8Array(data.sums.buffer);
                for (let i = 0; i < bytes.length; i += 24576)
                  encoded += btoa(String.fromCharCode(...bytes.subarray(i, i + 24576)));
              }
              resolve({ ms, adapter, encoded });
            };
            const start = performance.now();
            engine.postMessage(frameJob);
          }),
        { seed, eye, dump: !!dump },
      );
      if (dump) fs.writeFileSync(dump, Buffer.from(result.encoded, 'base64'));
      console.log(JSON.stringify({ adapter: result.adapter, ms: result.ms, browser: browser.version() }));
    }
  } finally {
    await browser.close();
  }
}
main().catch((e) => {
  console.error(e);
  process.exitCode = 1;
});
