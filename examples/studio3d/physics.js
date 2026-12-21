// The public WASM exports are the same Int ABI used by FastHs. Keep one
// staging buffer after the arena, never grow memory while views are live.
class RigidWorld {
  constructor(exports, cap) {
    this.f = exports;
    this.capacity = cap;
    this.ptr = BigInt(Math.ceil(Number(exports.__heap_base.value) / 8) * 8);
    this.size = exports.hs3_size(BigInt(cap));
    if (!this.size) throw new RangeError('Invalid rigid body capacity');
    this.buf = (this.ptr + this.size + 7n) & ~7n;
    const pages = Math.ceil((Number(this.buf) + cap * 160 - exports.memory.buffer.byteLength) / 65536);
    if (pages > 0) exports.memory.grow(pages);
    this.values = new Float64Array(exports.memory.buffer, Number(this.buf), 20 * cap);
  }
  reset(rows) {
    const f = this.f;
    if (rows.length > this.capacity || !f.hs3_init(this.ptr, this.size, BigInt(this.capacity)))
      throw new RangeError('Too many rigid bodies');
    this.n = rows.length;
    rows.forEach((r, i) => {
      if (r.length !== 20) throw new Error('Invalid rigid body record');
      this.values.set(r, 20 * i);
      if (!f.hs3_put(this.ptr, BigInt(i), this.buf + BigInt(i * 160)))
        throw new Error('Object ' + (i + 1) + ' has invalid physics settings');
    });
  }
  joint(index, first, second, localA, localB, rest) {
    this.values.set([first, second, ...localA, ...localB, rest]);
    return !!this.f.hs3_joint(this.ptr, BigInt(index), this.buf);
  }
  step(gravity = -9810, iterations = 10, ccd = false) {
    const tick = ccd ? this.f.hs3_ccd : this.f.hs3_step;
    const n = Number(tick(this.ptr, 120n, BigInt(iterations), BigInt(gravity)));
    if (n === -3) throw new Error('Too many continuous collisions in this step, Reduce speed or spread objects apart');
    if (n < 0) throw new Error(n === -1 ? 'Too many contacts, Spread objects apart' : 'Physics state out of range');
    return n;
  }
  impulse(index, point, impulse) {
    if (point.length !== 3 || impulse.length !== 3) return false;
    this.values.set(point, 0);
    this.values.set(impulse, 3);
    return !!this.f.hs3_impulse(this.ptr, BigInt(index), this.buf);
  }
  contact(index) {
    if (!this.f.hs3_contact(this.ptr, BigInt(index), this.buf)) return null;
    const [a, b, x, y, z, depth, impulse] = this.values;
    return { a, b, normal: [x, y, z], depth, impulse };
  }
  snapshot() {
    if (!this.f.hs3_read(this.ptr, 0n, BigInt(this.n), this.buf)) throw new Error('Could not read rigid body');
    return this.values.subarray(0, 20 * this.n);
  }
}
if (typeof module !== 'undefined') module.exports = RigidWorld;
