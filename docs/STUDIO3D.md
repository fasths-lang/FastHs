# FastHs Studio 3D

## Build and open

Run `make studio3d` with Clang and a compatible WebAssembly linker. Set `WASM_LD` if necessary. Open `build/studio3d/FastHs-Studio.html` in a browser with WebGL. The [builder](../tools/studio3d.py) embeds the scripts and WebAssembly locally.

1. Choose a demo, pause it, and step one frame at a time. Orbit in empty space, pan with the right mouse button and zoom with the wheel.
2. Select a body and change its mass, friction or restitution. Test a fast impact with continuous collision enabled. For mesh contacts compare the triangle option and the bounding volume approximation.
3. In mesh mode select faces, edges or vertices. Try extrusion or a loop cut before applying the modifier stack. Keep a scene copy before baking a deformation or replacing inputs with a Boolean result.
4. Unwrap UVs and inspect the checker pattern. Preview a material graph before applying it. For animation select a bone, change its transform and insert keyframes.
5. Use the path tracer to compare raw and denoised frames with matching samples, camera and resolution. Record which backend actually rendered the image. The CPU path is useful when WebGPU is unavailable.

## Reproduce a scene

A saved editable scene, an exported mesh and a renderer snapshot contain different data. Keep the editable version for undo and animation. Use the [headless example](../examples/studio3d/Demo.hs) for a native scene and [the browser suite](../tests/studio3d/browser.cjs) to check interactive behavior. The optional [DXR renderer](../tools/studio3d_dxr.py) and [orbit tool](../tools/studio3d_orbit.py) require a compatible Windows environment.

~~~sh
make test-studio3d
make test-studio3d-web
~~~

The browser tests require Node, Playwright and Chromium. See the [comparison guide](../bench/studio3d/README.md) for rendering and physics measurement boundaries.
