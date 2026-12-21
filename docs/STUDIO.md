# Scientific computing and media

Run [Studio.hs](../examples/studio/Studio.hs) in a new directory. The example exercises generated media, so inspect the files as well as the process exit code.

~~~sh
demo=$(mktemp -d build/demo.XXXXXXXX)
bin/fhs -O2 --recursion-limit=1024 examples/studio/Studio.hs -o "$demo/run"
(cd "$demo" && ./run)
~~~

For optimization start with [Optimize.hs](../examples/studio/Optimize.hs). Check the gradient against a directional derivative, test the Hessian-vector product on an analytic case and report the solver's termination condition. [Numeric.Reverse](../lib/Numeric/Reverse.hs) and [Numeric.QuasiNewton](../lib/Numeric/QuasiNewton.hs) expose the underlying computations.

For media pipelines record the dimensions, channel layout, color representation, sample rate and frame count at each conversion. Verify decoded content independently of a container's binary headers. The [test driver](../tests/studio_checks.py) uses independent scientific and media libraries.

## Local checks

~~~sh
python3 -m pip install --target build/studio/deps --only-binary=:all: numpy==1.26.4 scipy==1.14.1 Pillow==10.2.0 imageio-ffmpeg==0.8.2
make test-studio
make test-flow
~~~

Use [the comparison harness](../bench/studio/README.md) for measurements, [reusable buffers](FLOW.md) for repeated block processing, and [Studio 3D](STUDIO3D.md) for interactive scenes.
