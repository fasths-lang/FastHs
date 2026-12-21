const fs = require('node:fs'),
  assert = require('node:assert/strict');
const RigidWorld = require('../../examples/studio3d/physics.js');
const [bin, fixture] = process.argv.slice(2);
const bytes = fs.readFileSync(bin),
  { bodies, expected } = JSON.parse(fs.readFileSync(fixture));
const world = new RigidWorld(new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports, 32);
world.reset(bodies);
for (let i = 0; i < 180; i++) world.step();
const got = world.snapshot();
assert.equal(got.length, expected.length * 20);
expected.flat().forEach((x, i) => assert.ok(Math.abs(got[i] - x) < 1e-9, 'different state at ' + i));
assert.throws(() => world.reset(Array(33).fill(bodies[0])));
assert.throws(() => world.reset([[0]]));
world.reset(bodies);
assert.equal(world.contact(0), null);
assert.equal(world.impulse(0, [0, 0, 0], [1, 0, 0]), false);
assert.equal(world.impulse(1, [-1, 2.5, 0], [1, 0, 0]), true);
assert.ok(world.snapshot()[20 + 16] < 0);
let hit = false;
for (let i = 0; i < 180; i++)
  if (world.step() > 0) {
    const c = world.contact(0);
    assert.ok(c.a !== c.b && c.depth >= 0 && c.impulse >= 0);
    hit = true;
  }
assert.ok(hit);
for (const first of [true, false]) {
  world.reset([
    [0, -7, -45, 0, 0.1, 0.1, 0.1, 0, 0, 0, 1, 600, 0, 0, 0, 0, 0, 1, 0.5, 1],
    [1, 0, -45, 0, 0.01, 1, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0.5, 0],
  ]);
  assert.equal(world.step(0, 10, first), 0);
  assert.equal(world.step(0, 10, true), 1);
  assert.ok(Math.abs(world.snapshot()[1] + 3.22) < 1e-9);
}
console.log('WebAssembly and native 180-tick trajectories agree.');
