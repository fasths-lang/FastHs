// Embedded in a Blob worker so local HTML needs no server or network.
function traceWorker() {
  function arena(bytes, words, extra = 0) {
    const f = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
    const ptr = Math.ceil(Number(f.__heap_base.value) / 8) * 8,
      out = ptr + 8 * words;
    const pages = Math.ceil((out + extra - f.memory.buffer.byteLength) / 65536);
    if (pages > 0) f.memory.grow(pages);
    const data = new Float64Array(f.memory.buffer, ptr, words);
    return { f, ptr, out, data };
  }
  function setup(job, mode) {
    const { bytes, header, geometry, material, width, height, first, rows } = job;
    const n = geometry.length / 15;
    const ops = material.length ? (material.length - 7 * n) / 8 : 0;
    const offset = 28 + 34 * n + material.length,
      pixels = width * rows;
    const rgb = offset,
      words = offset + (mode === 'guide' ? 13 : mode === 'gpu' ? 0 : 3) * pixels;
    const { f, ptr, out, data } = arena(bytes, words, mode === 'gpu' ? 0 : pixels * 4);
    data.set(header);
    data.set(geometry, 28);
    data.set(material, 28 + 34 * n);
    data[25] = first;
    data[26] = rows;
    const args = [ptr, words, n, width, height, ops].map(BigInt);
    function tone(samples) {
      if (!f.hs3_tone(BigInt(ptr + 8 * rgb), BigInt(pixels), BigInt(samples), BigInt(out)))
        throw Error('Color conversion failed');
      return new Uint8ClampedArray(f.memory.buffer, out, 4 * pixels).slice();
    }
    return { f, ptr, data, args, rgb, pixels, n, ops, tone };
  }
  function cpu(job) {
    const { samples, filter } = job;
    const { f, data, args, rgb, tone } = setup(job, 'cpu');
    let done = 0;
    while (done < samples) {
      const count = Math.min(samples - done, Math.max(1, Math.min(done, 8)));
      data[22] = done;
      data[23] = count;
      if (!f.hs3_graph(...args)) throw Error('Scene, Invalid node link or camera setting');
      done += count;
      const rgba = tone(done);
      const linear =
        filter && done === samples ? Float32Array.from(data.subarray(rgb), (v) => v / done) : null;
      self.postMessage({ done, rgba, linear }, linear ? [rgba.buffer, linear.buffer] : [rgba.buffer]);
    }
  }
  function denoise(job) {
    const { f, data, args, ptr, pixels, rgb, tone } = setup(job, 'guide');
    if (!f.hs3_prepare(...args, 1n)) throw Error('Could not generate normals and depth');
    data.copyWithin(rgb + 3 * pixels, rgb, rgb + 7 * pixels);
    data.set(job.linear, rgb);
    if (
      !f.hs3_filter(
        BigInt(ptr + 8 * rgb),
        BigInt(13 * pixels),
        BigInt(job.width),
        BigInt(job.height),
        BigInt(job.filter),
      )
    )
      throw Error('Invalid denoising input');
    const rgba = tone(1);
    self.postMessage({ filtered: true, rgba }, [rgba.buffer]);
  }
  // Reuse the device and compiled pipelines for the open render dialog.
  // Scene buffers are private to a single render, including its accumulation.
  let cache;
  async function pipelines(shader) {
    if (cache?.shader === shader) return cache;
    const adapter = await navigator.gpu?.requestAdapter({ powerPreference: 'high-performance' });
    if (!adapter || adapter.info?.isFallbackAdapter || adapter.isFallbackAdapter)
      throw Error('No compatible WebGPU hardware adapter');
    const device = await adapter.requestDevice();
    device.lost.then(() => {
      if (cache?.device === device) cache = null;
    });
    try {
      const module = device.createShaderModule({ code: shader });
      const names = ['main', 'tonemap', 'guides', 'denoise'];
      const entries = await Promise.all(
        names.map(async (entryPoint) => [
          entryPoint,
          await device.createComputePipelineAsync({ layout: 'auto', compute: { module, entryPoint } }),
        ]),
      );
      cache = {
        device,
        shader,
        programs: Object.fromEntries(entries),
        name: ['WebGPU', adapter.info?.vendor, adapter.info?.architecture].filter(Boolean).join(' '),
      };
      return cache;
    } catch (error) {
      device.destroy();
      throw error;
    }
  }
  async function gpu(job) {
    const { width, height, samples, shader, filter, linearOnly } = job;
    const { device, programs, name } = await pipelines(shader);
    const buffers = [];
    try {
      const { f, data, args, n, ops, pixels } = setup(job, 'gpu');
      if (!f.hs3_prepare(...args, 0n)) throw Error('Could not build BVH');
      const packed = new Float32Array(data.subarray(28));
      const params = new Float32Array([...data.subarray(0, 28), n, width, height, ops, 1, 0]);
      const bytes = 16 * pixels,
        size = 4 * pixels;
      if (Math.max(bytes, packed.byteLength) > device.limits.maxStorageBufferBindingSize)
        throw Error('Scene exceeds GPU buffer limit');
      const flags = GPUBufferUsage;
      function alloc(size, usage = flags.STORAGE) {
        const b = device.createBuffer({ size, usage });
        buffers.push(b);
        return b;
      }
      const config = alloc(params.byteLength, flags.STORAGE | flags.COPY_DST);
      const scene = alloc(packed.byteLength, flags.STORAGE | flags.COPY_DST);
      const accum = alloc(bytes, flags.STORAGE | flags.COPY_SRC);
      const stage = alloc(linearOnly ? bytes : filter ? 2 * size : size, flags.MAP_READ | flags.COPY_DST);
      const display = linearOnly ? null : alloc(size, flags.STORAGE | flags.COPY_SRC);
      const normal = filter ? alloc(bytes) : null,
        base = filter ? alloc(bytes) : null,
        temp = filter ? alloc(bytes) : null;
      device.queue.writeBuffer(scene, 0, packed);
      self.postMessage({ adapter: name });
      function command(entry, bindings) {
        const pipeline = programs[entry];
        const group = device.createBindGroup({
          layout: pipeline.getBindGroupLayout(0),
          entries: Object.entries({ 0: config, ...bindings }).map(([binding, buffer]) => ({
            binding: +binding,
            resource: { buffer },
          })),
        });
        return (encoder) => {
          const pass = encoder.beginComputePass();
          pass.setPipeline(pipeline);
          pass.setBindGroup(0, group);
          pass.dispatchWorkgroups(Math.ceil(width / 8), Math.ceil(height / 8));
          pass.end();
        };
      }
      function submit(draw) {
        device.queue.writeBuffer(config, 0, params);
        const enc = device.createCommandEncoder();
        draw(enc);
        device.queue.submit([enc.finish()]);
      }
      const trace = command('main', { 1: scene, 2: accum });
      const tone = linearOnly ? null : command('tonemap', { 2: accum, 6: display });
      const batch = Math.max(1, Math.min(16, Math.floor(3600000 / pixels)));
      let done = 0,
        last = 0;
      while (done < samples) {
        const count = Math.min(samples - done, !linearOnly && !done && samples > batch ? 1 : batch);
        params[22] = done;
        params[23] = count;
        done += count;
        const final = done === samples;
        const present = final || (!linearOnly && (done === 1 || done - last >= Math.ceil(samples / 6)));
        params[32] = done;
        submit((enc) => {
          trace(enc);
          if (!present) return;
          if (linearOnly) enc.copyBufferToBuffer(accum, 0, stage, 0, bytes);
          else {
            tone(enc);
            enc.copyBufferToBuffer(display, 0, stage, 0, size);
          }
        });
        if (!present) continue;
        last = done;
        if (final && filter) {
          submit(command('guides', { 1: scene, 3: normal, 4: base }));
          let src = accum,
            dst = temp;
          for (let level = 0; level < filter; level++) {
            params[32] = level === 0 ? samples : 1;
            params[33] = level;
            submit(command('denoise', { 2: src, 3: normal, 4: base, 5: dst }));
            [src, dst] = [dst, src];
          }
          params[32] = 1;
          const resolve = command('tonemap', { 2: src, 6: display });
          submit((enc) => {
            resolve(enc);
            enc.copyBufferToBuffer(display, 0, stage, size, size);
          });
        }
        await stage.mapAsync(GPUMapMode.READ);
        if (linearOnly) {
          const sums = new Float32Array(stage.getMappedRange()).slice();
          stage.unmap();
          self.postMessage({ done, sums }, [sums.buffer]);
          return;
        }
        const mapped = new Uint8ClampedArray(stage.getMappedRange());
        function read(offset) {
          const result = mapped.slice(offset, offset + size);
          for (let j = 3; j < size; j += 4) if (result[j] !== 255) throw Error('GPU returned an invalid color');
          return result;
        }
        const raw = final && filter ? read(0) : null;
        const rgba = read(raw ? size : 0);
        stage.unmap();
        self.postMessage({ done, rgba, raw }, raw ? [rgba.buffer, raw.buffer] : [rgba.buffer]);
      }
    } finally {
      for (const buffer of buffers) buffer.destroy();
    }
  }
  self.onmessage = async ({ data: job }) => {
    try {
      if (job.linear) denoise(job);
      else if (job.shader) await gpu(job);
      else cpu(job);
    } catch (error) {
      self.postMessage({ error: String(error.message || error) });
    }
  };
}
