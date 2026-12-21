// Capture real simulation steps, independent of the host display refresh rate.
// Pass a fresh output directory. Encode %04d.jpg with ffmpeg at 30 fps.
const { chromium } = require('playwright-core');
const fs = require('node:fs/promises');
const path = require('node:path');
const { pathToFileURL } = require('node:url');

async function captureMotion(page, dir) {
  await page.addStyleTag({
    content: `
    .toolbar,.viewtop,#axes,#info,#hint,#gizmo,#editTools{display:none!important}
    #shotTitle{position:absolute;top:44px;left:52px;color:#f2f5fa;letter-spacing:1px;font:600 28px "Microsoft YaHei",sans-serif}
    #shotTitle small{display:block;color:#75f2ce;font:600 13px Consolas,monospace;letter-spacing:3px;margin-bottom:8px}
  `,
  });
  let number = 0;
  const shots = [
    ['chain', 'Pendulum chain', 190],
    ['fabric', 'Cloth and collisions', 150],
    ['jelly', 'Soft solid', 92],
    ['armature', 'Armature', 180],
    ['sculpt', 'Quad modeling', 0],
  ];
  for (const [name, title, end] of shots) {
    await page.evaluate(
      ({ name, title, index }) => {
        setScene(name);
        pause();
        editMode(false);
        let div = el('shotTitle');
        if (!div) {
          div = document.createElement('div');
          div.id = 'shotTitle';
          el('viewport').appendChild(div);
        }
        div.replaceChildren();
        const small = document.createElement('small');
        small.textContent = 'FASTHS STUDIO    /    0' + index;
        div.append(small, title);
      },
      { name, title, index: shots.findIndex((a) => a[0] === name) + 1 },
    );
    for (let i = 0; i < 90; i++) {
      await page.evaluate(
        ({ name, end, i }) => {
          const t = i / 89;
          seek(Math.round(t * end));
          camera.yaw = 0.5 - 0.92 * t;
          camera.pitch = 0.19;
          if (name === 'chain') {
            camera.distance = 14;
            camera.target = [-1.5, 2.4, 0];
          }
          if (name === 'fabric') {
            camera.distance = 10;
            camera.target = [0, 2.6, 0];
            camera.pitch = 0.45 - 0.32 * t;
          }
          if (name === 'jelly') {
            camera.distance = 9;
            camera.target = [0, 2.85 - 1.49 * t, 0];
            camera.pitch = 0.26;
          }
          if (name === 'armature') {
            camera.target = [0, 2.4, 0];
            camera.distance = 10.7;
          }
          if (name === 'sculpt') {
            camera.yaw = 0.24 + 1.12 * t;
            camera.pitch = 0.45;
            if ([12, 30, 47, 65].includes(i)) {
              const op = i === 12 ? 'inset' : i === 30 ? 'extrude' : 'catmull';
              const m = operate(localMesh(selected()), 'face', [3], op, i === 30 ? 0.95 : 0.19);
              installMesh(selected(), m);
              commit();
            }
            wire = i >= 50 && i < 65;
          }
          render();
          if (frame !== Math.round(t * end) || renderer.gl.getError() || !el('notice').hidden)
            throw Error('capture failed: ' + name);
        },
        { name, end, i },
      );
      await page.screenshot({
        type: 'jpeg',
        quality: 96,
        path: path.join(dir, String(number++).padStart(4, '0') + '.jpg'),
      });
    }
    console.log(name, number);
  }
}

async function capture() {
  const [pageName, dir] = process.argv.slice(2);
  if (!pageName || !dir) throw Error('usage: node record.cjs FastHs-Studio.html new-frame-directory');
  await fs.mkdir(dir);
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.CHROMIUM_PATH,
    args: process.env.SOFTWARE_GL ? ['--use-angle=swiftshader'] : [],
  });
  try {
    const page = await browser.newPage({ viewport: { width: 1280, height: 720 } });
    await page.goto(pathToFileURL(path.resolve(pageName)).href);
    await page.waitForSelector('body[data-ready=true]');
    await page.addStyleTag({
      content: 'header,aside,#timeline{display:none}main{display:block;height:100vh}#viewport{height:100%}',
    });
    if (process.argv.includes('--motion')) {
      await captureMotion(page, dir);
      return;
    }
    let number = 0;
    for (const [name, frames, ticks] of [
      ['wall', 120, 158],
      ['tower', 90, 228],
      ['domino', 105, 665],
      ['rain', 105, 345],
    ]) {
      await page.evaluate((name) => {
        setScene(name);
        pause();
      }, name);
      let done = 0;
      for (let i = 0; i < frames; i++) {
        const t = i / (frames - 1),
          next = Math.round(t * ticks);
        const jpg = await page.evaluate(
          ({ name, t, count }) => {
            for (let j = 0; j < count; j++) world.step(-9810, 10);
            updateSim();
            if (name === 'wall') {
              camera.distance = 14.4 + t * 1.3;
              camera.yaw = 0.77 - 0.91 * t;
              camera.pitch = 0.3 + 0.26 * t;
              camera.target = [0, 1.67, -1.65 * t];
            } else if (name === 'tower') {
              camera.distance = 15.6;
              camera.yaw = -0.65 + 0.95 * t;
              camera.pitch = 0.25 + 0.34 * t;
              camera.target = [0, 2.78 - 1.35 * t, 0];
            } else if (name === 'domino') {
              camera.distance = 13.9;
              camera.pitch = 0.61 + 0.14 * t;
              camera.yaw = 0.4 - 0.82 * t;
              camera.target = [0, 0.77, 0];
            } else {
              camera.distance = 16.5;
              camera.pitch = 0.38 + 0.48 * t;
              camera.yaw = -0.63 + 0.92 * t;
              camera.target = [0, 2.92 - 2.75 * Math.min(1, t * 1.8), 0];
            }
            renderer.draw(objects, null, true, false);
            if (renderer.gl.getError()) throw Error('WebGL frame failed');
            return el('canvas').toDataURL('image/jpeg', 0.97).split(',')[1];
          },
          { name, t, count: next - done },
        );
        done = next;
        await fs.writeFile(
          path.join(dir, String(number++).padStart(4, '0') + '.jpg'),
          Buffer.from(jpg, 'base64'),
        );
      }
      console.log(name, frames, 'frames');
    }
  } finally {
    await browser.close();
  }
}
capture().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
