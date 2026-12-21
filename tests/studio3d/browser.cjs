// Run using Playwright's Chromium or CHROMIUM_PATH pointing to Chrome / Edge.
const { chromium } = require('playwright-core');
const { pathToFileURL } = require('node:url');
const path = require('node:path');
const fs = require('node:fs/promises');
const assert = require('node:assert/strict');

async function test() {
  const target = path.resolve(process.argv[2] || 'build/studio3d/FastHs-Studio.html');
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.CHROMIUM_PATH,
    args: ['--use-angle=swiftshader'],
  });
  try {
    const page = await browser.newPage({ viewport: { width: 1330, height: 810 } });
    const errors = [],
      remote = [];
    page.on('pageerror', (e) => errors.push(e.message));
    page.on('console', (m) => {
      if (m.type() === 'error') errors.push(m.text());
    });
    page.on('request', (r) => {
      if (/^https?:/.test(r.url())) remote.push(r.url());
    });
    await page.goto(pathToFileURL(target).href);
    assert.equal(await page.locator('body').getAttribute('data-ready'), 'true', errors.join('\n'));
    const stats = await page.evaluate(() => {
      const gl = renderer.gl,
        pixels = new Uint8Array(gl.drawingBufferWidth * gl.drawingBufferHeight * 4);
      gl.readPixels(0, 0, gl.drawingBufferWidth, gl.drawingBufferHeight, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
      let orange = 0,
        cyan = 0;
      for (let i = 0; i < pixels.length; i += 4) {
        if (pixels[i] > 180 && pixels[i + 1] < 135) orange++;
        if (pixels[i + 1] > 120 && pixels[i + 1] - pixels[i] > 50) cyan++;
      }
      return { orange, cyan, draws: renderer.draws, error: gl.getError() };
    });
    assert.ok(
      stats.orange > 1500 && stats.cyan > 5000 && stats.draws <= 7 && !stats.error,
      JSON.stringify(stats),
    );
    const seek = async (n) =>
      page.locator('#time').evaluate((e, n) => {
        e.value = n;
        e.dispatchEvent(new Event('input'));
      }, n);
    await seek(44);
    const pose = () => page.evaluate(() => objects.map((b) => b.p));
    const hit = await pose();
    assert.ok(hit[1][2] < 0 && hit.slice(2).some((p) => Math.abs(p[2] + 1.63) > 0.35));
    await seek(0);
    await seek(44);
    assert.deepEqual(await pose(), hit);
    await page.click('#first');
    await page.click('#play');
    await page.waitForFunction(() => frame > 0);
    await page.click('#play');
    assert.ok(await page.evaluate(() => !playing));
    await page.click('#first');
    await page.click('#next');
    assert.equal(await page.locator('#frame').textContent(), '001');
    await page.click('#back');
    assert.equal(await page.locator('#frame').textContent(), '000');
    await page.click('#wire');
    await page.click('#solid');
    await page.click('#perspective');
    assert.ok(await page.evaluate(() => camera.orthographic));
    await page.click('#home');
    await page.locator('#p0').fill('1.2');
    await page.locator('#p0').press('Enter');
    assert.equal((await pose())[1][0], 1.2);
    await page.click('#undo');
    assert.equal((await pose())[1][0], -0.4);
    await page.click('#redo');
    assert.equal((await pose())[1][0], 1.2);
    await page.click('#move');
    await page.waitForFunction(() => axisEnds.length === 3);
    const xy = await page.evaluate(() => {
      const [a, b] = axisEnds[0],
        r = el('canvas').getBoundingClientRect();
      return [(a[0] + b[0]) / 2 + r.left, (a[1] + b[1]) / 2 + r.top];
    });
    await page.mouse.move(...xy);
    await page.mouse.down();
    await page.mouse.move(xy[0] + 44, xy[1] + 5, { steps: 4 });
    await page.mouse.up();
    assert.ok((await pose())[1][0] > 1.5, 'axis drag');
    await page.click('#duplicate');
    assert.equal((await pose()).length, 51);
    await page.click('#remove');
    assert.equal((await pose()).length, 50);
    await page.waitForSelector('#gizmo [data-axis]');
    assert.equal(
      await page.locator('#kick').evaluate((button) => {
        button.click();
        return document.querySelectorAll('#gizmo [data-axis]').length;
      }),
      0,
      'the previous tool must release its hit targets immediately',
    );
    const shot = await page.evaluate(() => {
      const [x, y] = camera.screen(selected().p),
        r = el('canvas').getBoundingClientRect();
      return [x + r.left, y + r.top];
    });
    await page.mouse.click(...shot);
    await page.waitForFunction(() => playing && frame > 0);
    assert.ok(await page.evaluate(() => sel === 49 && Math.abs(Math.hypot(...start[sel].v) - 9) < 1e-6));
    await page.click('#play');
    await page.click('#select');
    for (const scene of ['tower', 'rain', 'domino', 'empty']) {
      await page.selectOption('#preset', scene);
      await seek(100);
      await page.evaluate(() => render());
      assert.ok(
        await page.evaluate(
          () => objects.every((b) => row(b).every(Number.isFinite)) && renderer.gl.getError() === 0,
        ),
      );
    }
    await page.click('#add');
    await page.click('#addTorus');
    await page.click('#add');
    await page.click('#addCylinder');
    assert.ok(
      await page.evaluate(() => objects[2].p[1] - objects[1].p[1] > objects[1].h[1] + objects[2].h[1]),
    );
    await page.setInputFiles('#file', {
      name: 'pyramid.obj',
      mimeType: 'text/plain',
      buffer: Buffer.from('v 0 1 0\nv 0 0 1\nv 1 0 -1\nv -1 0 -1\nf -4 -3 -2\nf 1 3 4\nf 1 4 2\nf 2 4 3\n'),
    });
    await page.waitForFunction(() => selected()?.name === 'pyramid');
    const grab = async (key) => {
      const event = page.waitForEvent('download');
      await page.click('#' + key);
      return fs.readFile(await (await event).path());
    };
    const scene = await grab('save');
    assert.equal(JSON.parse(scene).objects.length, 3);
    assert.ok((await grab('obj')).toString().includes('\nf '));
    assert.ok((await grab('export')).subarray(0, 8).equals(Buffer.from('89504e470d0a1a0a', 'hex')));
    await page.selectOption('#preset', 'wall');
    await page.setInputFiles('#file', { name: 'scene.json', mimeType: 'application/json', buffer: scene });
    await page.waitForFunction(() => objects.length === 4 && objects[3].name === 'pyramid');
    const before = await pose();
    await page.setInputFiles('#file', {
      name: 'bad.obj',
      mimeType: 'text/plain',
      buffer: Buffer.from('v 0 0 0\nf 1 2 3'),
    });
    await page.waitForFunction(() => !el('notice').hidden);
    assert.deepEqual(await pose(), before);
    const preset = async (key) => page.selectOption('#preset', key);
    const roundTrip = async () => {
      const data = await grab('save');
      const count = JSON.parse(data).objects.length;
      await preset('empty');
      await page.setInputFiles('#file', { name: 'again.json', mimeType: 'application/json', buffer: data });
      await page.waitForFunction((n) => objects.length === n + 1 && el('preset').value === 'custom', count, {
        timeout: 3000,
      });
    };
    await preset('bounce');
    await seek(180);
    assert.ok(
      await page.evaluate(
        () => objects[0].ccd && Math.abs(objects[1].p[0]) <= 3.11 && Math.abs(objects[1].v[0]) > 599,
      ),
    );
    await roundTrip();
    assert.ok(await page.isChecked('#ccd'));
    await preset('chain');
    await seek(110);
    assert.ok(
      await page.evaluate(() =>
        objects
          .slice(2)
          .every((b) => Math.abs(Math.hypot(...minus(b.p, objects[b.link.to].p)) - 0.77) < 0.08),
      ),
    );
    await roundTrip();
    await page.locator('#outliner button').first().click();
    await page.click('#remove');
    assert.ok(await page.evaluate(() => !objects[1].link && objects[2].link.to === 1));
    await preset('wall');
    await page.selectOption('#linkTarget', '2');
    await page.selectOption('#jointKind', 'hinge');
    assert.ok(await page.evaluate(() => objects[1].link.kind === 'hinge' && objects[1].link.to === 2));
    await roundTrip();
    await seek(16);
    assert.ok(await page.evaluate(() => objects.every((b) => row(b).every(Number.isFinite))));
    for (const name of ['fabric', 'armature', 'jelly']) {
      await preset(name);
      const data = () => page.evaluate(() => deformed.get(selected()).points);
      const initial = await data();
      await seek(59);
      const posed = await data();
      assert.notDeepEqual(posed, initial, name);
      assert.ok(posed.flat().every(Number.isFinite));
      if (name === 'fabric') assert.deepEqual(posed[0], initial[0]);
      await seek(0);
      await seek(59);
      assert.deepEqual(await data(), posed, 'repeatable ' + name);
      await roundTrip();
      await seek(59);
      assert.deepEqual(await data(), posed, 'scene load ' + name);
      if (name === 'armature') {
        await page.selectOption('#boneIndex', '2');
        await page.fill('#angleZ', '65');
        await page.click('#setKey');
        assert.ok(await page.evaluate(() => selected().fx.tracks[2].some(([k]) => k === 59)));
        assert.notDeepEqual(await data(), posed);
        await page.click('#dropKey');
        assert.deepEqual(await data(), posed);
      }
      const file = (await grab('obj')).toString();
      assert.ok(file.includes('\nf ') && !file.includes('NaN'));
      await page.click('#freeze');
      assert.ok(await page.evaluate(() => !selected().fx && !!selected().mesh && deformed.size === 0));
    }
    await preset('sculpt');
    const clickCenter = async () => {
      const xy = await page.evaluate(() => {
        const [x, y] = camera.screen(selected().p),
          r = el('canvas').getBoundingClientRect();
        return [x + r.left, y + r.top];
      });
      await page.mouse.click(...xy);
      assert.equal(await page.evaluate(() => marked.length), 1);
    };
    await clickCenter();
    await page.click('#applyEdit');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 10);
    await page.click('#undo');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 6);
    await page.click('#redo');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 10);
    await page.click('#undo');
    await page.selectOption('#component', 'edge');
    await clickCenter();
    await page.selectOption('#operation', 'loop');
    await page.click('#applyEdit');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 10);
    await page.click('#undo');
    await page.selectOption('#operation', 'bevel');
    await page.click('#applyEdit');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 26);
    await page.selectOption('#operation', 'catmull');
    await page.click('#applyEdit');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 96);
    await roundTrip();
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 96);
    assert.ok(
      await page.evaluate(() => {
        const cube = () => localMesh(box('test', zero(), [1, 1, 1], colors[2]));
        function closed(m) {
          return (
            [...surfaceEdges(m.faces)].every((e) => e.length === 2) && m.points.flat().every(Number.isFinite)
          );
        }
        const shell = solidify(
          {
            points: [
              [0, 0, 0],
              [1, 0, 0],
              [1, 1, 0],
              [0, 1, 0],
            ],
            faces: [[0, 1, 2, 3]],
          },
          0.25,
        );
        const curved = quadLevel(cube(), true),
          reference = polygonLevel(cube(), true);
        const eq = curved.points.every((v) =>
          reference.points.some((p) => Math.hypot(...minus(p, v)) < 1e-10),
        );
        const cut = loopCut(cube(), [0, 1]);
        const merged = operate(cube(), 'vertex', [0, 1], 'weld', 0);
        return (
          eq &&
          closed(curved) &&
          closed(shell) &&
          closed(cut) &&
          closed(merged) &&
          closed(bevel(cube(), 0.1)) &&
          closed(operate(cube(), 'edge', [[0, 1]], 'split', 0.1)) &&
          closed(operate(cube(), 'face', [1], 'inset', 0.25)) &&
          closed(operate(cube(), 'face', [], 'tri', 0)) &&
          closed(operate(cube(), 'face', [], 'mirror', 0)) &&
          closed(operate(cube(), 'face', [], 'smooth', 0.3)) &&
          operate(cube(), 'face', [0], 'delete', 0).faces.length === 5 &&
          operate(cube(), 'vertex', [0, 1, 2], 'fill', 0).faces.length === 7 &&
          operate(cube(), 'vertex', [0], 'x', 1).points[0][0] === 0 &&
          operate(cube(), 'vertex', [0], 'y', 1).points[0][1] === 0 &&
          operate(cube(), 'vertex', [0], 'z', 1).points[0][2] === 0 &&
          operate(cube(), 'edge', [[0, 1]], 'scale', 2).points[0][0] === -2 &&
          operate(cube(), 'face', [1], 'flip', 0).faces[1][0] === 6
        );
      }),
    );
    console.log('PASS continuous impacts, links, skin keys, cloth, volume, mesh editing and round trips');

    await preset('jelly');
    await seek(62);
    assert.ok(
      await page.evaluate(() => {
        const b = selected(),
          center = linkWorld(b, average(deformed.get(b).points));
        const [x, y] = camera.screen(center);
        return Number.isFinite(hitDistance(b, ...camera.ray(x, y)));
      }),
    );
    await preset('sculpt');
    await page.selectOption('#component', 'brush');
    const pt = await page.evaluate(() => {
      const [x, y] = camera.screen(selected().p),
        r = el('canvas').getBoundingClientRect();
      return [x + r.left, y + r.top];
    });
    await page.mouse.move(...pt);
    await page.mouse.down();
    await page.mouse.move(pt[0] + 22, pt[1], { steps: 3 });
    await page.mouse.up();
    assert.ok(
      await page.evaluate(
        () => localMesh(selected()).faces.length === 1536 && Math.max(...selected().h) > 1.35,
      ),
    );
    await page.click('#undo');
    assert.equal(await page.evaluate(() => localMesh(selected()).faces.length), 6);
    await preset('rotor');
    await seek(1);
    const rotorHit = await pose();
    assert.ok(Math.abs(rotorHit[2][0]) > 1, 'half-turn impact occurs between endpoints');
    await seek(0);
    await page.uncheck('#ccd');
    await seek(1);
    assert.equal((await pose())[2][0], 0);
    await preset('net');
    await roundTrip();
    assert.ok(await page.isChecked('#coupled'));
    assert.equal(await page.inputValue('#selfSize'), '0.11');
    await seek(60);
    const caught = await pose();
    assert.ok(caught[2][1] > 2 && (await page.evaluate(() => objects[2].v[1] > 0)));
    await seek(0);
    await seek(60);
    assert.deepEqual(await pose(), caught);
    await seek(0);
    await page.uncheck('#coupled');
    await seek(50);
    const fall = 4.6 - (9.81 * 100 * 101) / (2 * 120 * 120);
    assert.ok(
      Math.abs((await pose())[2][1] - fall) < 1e-8,
      'disabled proxy allows free fall through the net',
    );
    await preset('cargo');
    assert.ok(await page.isChecked('#surfaceContact'));
    await roundTrip();
    await seek(60);
    assert.ok(await page.evaluate(() => objects[2].p[1] > 2 && Math.hypot(...objects[2].spin) > 0.01));
    const cargo = await pose();
    await seek(0);
    await seek(60);
    assert.deepEqual(await pose(), cargo);
    await seek(0);
    await page.uncheck('#coupled');
    await seek(48);
    assert.ok((await pose())[2][1] < 1.6);
    await preset('thread');
    await roundTrip();
    const heightAtCenter = (id) =>
      page.evaluate((i) => {
        const b = objects[i];
        return b.p[1] + deformed.get(b).points[40][1];
      }, id);
    assert.ok(await page.isChecked('#meshContact'));
    await seek(58);
    assert.ok((await heightAtCenter(1)) < 0.1 && (await heightAtCenter(2)) > 2.3);
    await seek(0);
    await page.uncheck('#meshContact');
    await seek(58);
    assert.ok((await heightAtCenter(1)) > 2.3, 'OBB proxy covers the hole');
    await preset('empty');
    assert.ok(
      await page.evaluate(() => {
        const a = box('a', zero(), [1, 1, 1], colors[2]),
          b = localMesh(a),
          c = copy(b);
        c.points = c.points.map(([x, y, z]) => [x + 2 - 1e-11, y, z]);
        const thin = meshBoolean(b, c, 'intersect', 'rational');
        if (Math.abs(signedVolume(thin) - 4e-11) > 1e-13) return false;
        installMesh(a, thin);
        change(() => {
          objects.push(a);
          sel = 1;
        });
        return Math.abs(signedVolume(localMesh(selected())) - 4e-11) < 1e-13;
      }),
    );
    await roundTrip();
    assert.ok(await page.evaluate(() => Math.abs(signedVolume(localMesh(selected())) - 4e-11) < 1e-13));

    await preset('armature');
    await seek(17);
    await page.click('#solveIK');
    const tip = () => page.evaluate(() => deformed.get(selected()).joints.at(-1));
    const ik = await tip();
    assert.ok(Math.hypot(ik[0] - 2, ik[1] - 1.4, ik[2]) < 1e-6);
    assert.ok(
      await page.evaluate(() =>
        selected().fx.tracks.every((track) => track.filter((k) => k[0] === 17).length === 1),
      ),
    );
    await roundTrip();
    await seek(17);
    assert.deepEqual(await tip(), ik);
    await page.fill('#goalX', '99');
    await page.click('#solveIK');
    assert.ok(
      await page.evaluate(() => {
        const p = deformed.get(selected()).joints;
        return Math.abs(Math.hypot(...minus(p.at(-1), p[0])) - 5) < 1e-6;
      }),
      'unreachable target preserves length',
    );
    await preset('workshop');
    assert.ok(
      await page.evaluate(() => {
        const cube = () => localMesh(box('cube', zero(), [1, 1, 1], colors[3]));
        const a = cube(),
          b = cube();
        b.points = b.points.map((p) => plus(p, [1, 0, 0]));
        for (const [op, v] of [
          ['union', 12],
          ['subtract', 4],
          ['intersect', 4],
        ]) {
          for (const mode of ['fast', 'rational']) {
            const m = meshBoolean(a, b, op, mode);
            if (Math.abs(signedVolume(m) - v) > 1e-7) return false;
          }
        }
        const shift = (m) => ({
          faces: m.faces,
          points: m.points.map((p) => plus(p, [1e9, -1e9, 1e9])),
        });
        if (signedVolume(meshBoolean(shift(a), shift(b), 'intersect')) !== 4) return false;
        const remesh = voxelQuads(a, 8);
        if (remesh.faces.length !== 384 || remesh.points.length !== 386 || signedVolume(remesh) !== 8)
          return false;
        const invalid = (fn) => {
          try {
            fn();
            return false;
          } catch {
            return true;
          }
        };
        const open = cube();
        open.faces.pop();
        const far = cube();
        far.points = far.points.map((p) => plus(p, [9, 0, 0]));
        const data = sceneData(),
          wrong = copy(data),
          bad = copy(data);
        wrong.objects[0].uv = [[[0, 0]]];
        bad.objects[0].mods = [{ kind: 'unknown', value: 0, on: true }];
        if (
          !invalid(() => importScene(wrong)) ||
          !invalid(() => importScene(bad)) ||
          !invalid(() => meshBoolean(open, b, 'union')) ||
          !invalid(() => meshBoolean(a, far, 'intersect')) ||
          !invalid(() => voxelQuads(open, 8)) ||
          !invalid(() => voxelQuads(a, 50))
        )
          return false;
        const obj = 'v 0 0 0\nv 1 0 0\nv 0 1 0\nvt 0 0\nvt 1 0\nvt 0 1\nf 1/-3 2/-2 3/-1';
        return (
          parseObj(obj).uv[0][2][1] === 1 &&
          invalid(() => parseObj(obj + '0')) &&
          ['atlas', 'xy', 'xz', 'box', 'sphere'].every((method) =>
            unwrapMesh(a, method).flat(2).every(Number.isFinite),
          )
        );
      }),
    );
    await page.click('#boolApply');
    const volume = () => page.evaluate(() => signedVolume(localMesh(selected())));
    const cutVolume = await volume();
    assert.ok(Math.abs(cutVolume - (2.8 * 2.8 - 16 * Math.sin(Math.PI / 16) * 0.82 ** 2) * 1.6) < 1e-5);
    assert.equal((await pose()).length, 5);
    await page.click('#undo');
    assert.equal((await pose()).length, 6);
    await page.click('#redo');
    await page.click('#retopo');
    assert.ok(Math.abs((await volume()) - cutVolume) < 0.4);
    assert.ok(await page.evaluate(() => localMesh(selected()).faces.every((f) => f.length === 4)));
    await page.click('#undo');
    await page.click('#undo');
    await page.click('#addMod');
    await page.selectOption('#modKind', 'catmull');
    await page.click('#addMod');
    assert.ok(
      await page.evaluate(
        () => currentMesh(selected()).faces.length > 26 && localMesh(selected()).faces.length === 6,
      ),
    );
    await page.click('#stack button[title="Move up"]:enabled');
    assert.equal(await page.evaluate(() => selected().mods[0].kind), 'catmull');
    await page.locator('#stack input[type="checkbox"]').first().uncheck();
    assert.equal(await page.evaluate(() => currentMesh(selected()).faces.length), 26);
    await roundTrip();
    assert.ok(
      await page.evaluate(() => !selected().mods[0].on && currentMesh(selected()).faces.length === 26),
    );
    await page.click('#bake');
    assert.ok(await page.evaluate(() => !selected().mods && localMesh(selected()).faces.length === 26));
    await page.click('#uvOpen');
    const uvBox = await page.locator('#uvCanvas').boundingBox();
    const checker = () => page.evaluate(() => el('uvPreview').toDataURL());
    const beforeUV = await checker();
    const x = uvBox.x + (uvBox.width * (28 + 794 / 12)) / 850;
    const y = uvBox.y + uvBox.height * (1 - (28 + 794 / 12) / 850);
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + 12, y - 8, { steps: 3 });
    await page.mouse.up();
    assert.ok(await page.evaluate(() => el('uvStatus').textContent.includes(' 4 ')));
    await page.click('#uvRotate');
    await page.selectOption('#uvMode', 'all');
    await page.click('#uvShrink');
    assert.ok((await checker()) !== beforeUV, 'preview reflects the edited UVs');
    await page.click('#uvSave');
    const edited = await page.evaluate(() => selected().uv);
    assert.notDeepEqual(edited, await page.evaluate(() => unwrapMesh(localMesh(selected()), 'atlas')));
    await page.click('#uvOpen');
    await page.click('#uvShrink');
    await page.click('#uvCancel');
    assert.deepEqual(await page.evaluate(() => selected().uv), edited);
    await roundTrip();
    assert.deepEqual(await page.evaluate(() => selected().uv), edited);
    const uvObj = (await grab('obj')).toString();
    assert.ok(uvObj.includes('\nvt ') && /\nf \d+\/\d+ /.test(uvObj));
    assert.deepEqual(await page.evaluate((s) => parseObj(s).uv.slice(0, 26), uvObj), edited);
    await preset('workshop');
    await page.click('#boolApply');
    await page.evaluate(() => {
      el('traceWidth').value = '320';
      el('traceEngine').value = 'cpu';
      el('traceAspect').value = 'wide';
      el('traceSamples').value = '2';
    });
    await page.click('#traceOpen');
    await page.waitForFunction(() => !el('traceStart').disabled);
    assert.ok(
      await page.evaluate(() => {
        const c = el('traceCanvas'),
          a = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
        let orange = 0,
          green = 0;
        for (let j = 0; j < a.length; j += 4) {
          if (a[j] > a[j + 1] + 25) orange++;
          if (a[j + 1] > a[j] + 40) green++;
        }
        return el('traceProgress').value === 1 && orange > 150 && green > 1000;
      }),
      await page.textContent('#traceStatus'),
    );
    const preview = await grab('traceSave');
    assert.equal(preview.readUInt32BE(16), 320);
    assert.equal(preview.readUInt32BE(20), 180);
    await page.click('#traceStart');
    await page.waitForFunction(() => !el('traceStart').disabled);
    assert.deepEqual(await grab('traceSave'), preview);
    await page.selectOption('#traceSamples', '128');
    await page.click('#traceStart');
    await page.click('#traceStop');
    assert.ok(await page.isEnabled('#traceStart'));
    await page.click('#traceClose');
    const settings = await page.evaluate(() => renderSettings());
    await roundTrip();
    assert.deepEqual(await page.evaluate(() => renderSettings()), settings);
    await preset('materials');
    await page.click('#editMaterial');
    await page.waitForFunction(() => el('nodePreview').dataset.ready === 'true');
    const initialBall = await page.evaluate(() => el('nodePreview').toDataURL());
    await page.selectOption('#materialPreset', 'glass');
    await page.click('#loadMaterial');
    await page.fill('#ior', '1.33');
    await page.locator('#ior').press('Tab');
    await page.click('#saveMaterial');
    await roundTrip();
    assert.equal(await page.evaluate(() => selected().graph.ior), 1.33);
    await page.click('#editMaterial');
    assert.ok(await page.isChecked('#glass'));
    await page.selectOption('#materialPreset', 'tile');
    await page.click('#loadMaterial');
    await page.click('#saveMaterial');
    await page.click('#editMaterial');
    assert.ok(await page.isDisabled('#ior'));
    await page.selectOption('#materialPreset', 'ore');
    await page.click('#loadMaterial');
    await page.waitForFunction(() => el('nodePreview').dataset.ready === 'true');
    assert.notEqual(await page.evaluate(() => el('nodePreview').toDataURL()), initialBall);
    await page.selectOption('#nodeType', '9');
    await page.click('#addNode');
    await page.locator('#nodeList input[type=number]').last().fill('.75');
    await page.locator('#outputs select').nth(2).selectOption('10');
    await page.click('#saveMaterial');
    const graph = await page.evaluate(() => selected().graph);
    assert.equal(graph.nodes[10].value, 0.75);
    assert.equal(graph.outputs[2], 10);
    await page.click('#undo');
    assert.equal(await page.evaluate(() => selected().graph.nodes.length), 8);
    await page.click('#redo');
    await roundTrip();
    assert.deepEqual(await page.evaluate(() => selected().graph), graph);
    assert.ok(
      await page.evaluate(() => {
        const d = copy(sceneData());
        d.objects[0].graph.nodes[2].op = 4;
        d.objects[0].graph.nodes[2].inputs = [2, 0, 1];
        try {
          importScene(d);
          return false;
        } catch {
          return selected().graph.nodes[2].op === 3;
        }
      }),
    );
    await page.evaluate(() => {
      el('traceEngine').value = 'cpu';
      el('traceFilter').value = '2';
      el('traceSamples').value = '2';
    });
    await page.click('#traceOpen');
    await page.waitForFunction(() => !el('traceStart').disabled);
    assert.equal(await page.getAttribute('#traceDevice', 'data-backend'), 'cpu');
    assert.ok(await page.isVisible('#traceCompare'), await page.textContent('#traceStatus'));
    const filtered = await grab('traceSave');
    const dxr = await grab('traceExport');
    assert.equal(dxr.toString('ascii', 0, 8), 'FHS3DXR1');
    const [w, h, n, ops, samples, levels] = Array.from({ length: 6 }, (_, j) => dxr.readUInt32LE(8 + 4 * j));
    assert.ok(n > 0 && ops > 0 && samples === 2 && levels === 2);
    assert.equal(dxr.length, 32 + 8 * (28 + 22 * n + 8 * ops));
    assert.equal(dxr.readDoubleLE(32 + 8 * 26), h);
    assert.equal(w, await page.evaluate(() => el('traceCanvas').width));
    await page.click('#traceCompare');
    assert.notDeepEqual(await grab('traceSave'), filtered);
    await page.click('#traceCompare');
    assert.deepEqual(await grab('traceSave'), filtered);
    // Simulate missing WebGPU inside each render worker, even on hardware CI.
    await page.evaluate(() => {
      const source = traceWorker.toString();
      traceWorker.toString = () =>
        `function () { Object.defineProperty(navigator, "gpu", {value: undefined}); (${source})(); }`;
      el('traceEngine').value = 'auto';
    });
    await page.click('#traceStart');
    await page.waitForFunction(() => !el('traceStart').disabled);
    assert.equal(await page.getAttribute('#traceDevice', 'data-backend'), 'cpu');
    assert.match(await page.textContent('#traceDevice'), /No compatible WebGPU/);
    assert.deepEqual(await grab('traceSave'), filtered);
    await page.selectOption('#traceEngine', 'gpu');
    await page.click('#traceStart');
    await page.waitForFunction(() => !el('traceStart').disabled);
    assert.match(await page.textContent('#traceStatus'), /No compatible WebGPU/);
    assert.ok(await page.isDisabled('#traceSave'));
    await page.evaluate(() => {
      delete traceWorker.toString;
    });
    await page.click('#traceClose');
    console.log('PASS material graphs, preview, saved connections, denoising and device fallback');
    console.log(
      'PASS swept rotation, coupled net, IK, closed CSG, quad remeshing, stack order, UV and offline progressive path tracing',
    );

    await page.setViewportSize({ width: 390, height: 844 });
    await page.waitForTimeout(150);
    assert.ok(await page.evaluate(() => document.body.scrollWidth <= 390 && renderer.gl.getError() === 0));
    assert.deepEqual(remote, []);
    assert.deepEqual(errors, []);
    console.log(
      'PASS WebGL, WASM playback, rewind, editing, four presets, OBJ, JSON, PNG, mobile layout and offline resources',
    );
  } finally {
    await browser.close();
  }
}
test().catch((e) => {
  console.error(e);
  process.exitCode = 1;
});
