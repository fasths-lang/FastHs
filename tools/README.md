# FastHs tools

Run commands from the repository root. Compiler builds use [the verifier](../docs/Z3.md). The separate [design client](../docs/SPEC_DESIGN.md) renders interactive reviews. See [backend tools](../docs/BACKEND.md) for schemas, routes and state machines.

## Maintain the static site

`site/index.html` is the landing page. The CPU and GPU charts in `site/home.js` use the [21 December median times](https://github.com/fasths-lang/FastHs/blob/cdc8a760a357cef92fefc330cd02e2b51024be0e/bench/release-dadbe4a/summary.csv). Keep the chart values, hardware details and report links together when updating measurements. To run a program in the browser open the [playground](../docs/PLAYGROUND.md).

[Train a Transformer](../docs/LLM_FROM_SCRATCH.md) and [Qwen LoRA](../docs/QWEN_LORA.md) are the tutorial sources. The renderer uses `tools/guide.html` and rewrites local links to the project on GitHub. Rebuild after editing either the template or a tutorial.

~~~sh
python3 -m pip install markdown-it-py==3.0.0 Pygments==2.17.2
python3 tools/render_guides.py
python3 tools/render_guides.py --check
python3 tests/test_preview_docs.py
python3 tests/test_site.py
python3 -m http.server 8713 --bind 127.0.0.1 --directory site
~~~

Run `make design-demo` followed by `python3 -B tools/site_design.py` to refresh the [interactive review](../site/design.html). Check the one changed input in 3D Layers before publishing.

For the separate WebAssembly artifact follow [Rebuild and test](../docs/PLAYGROUND.md#rebuild-and-test). Serve only the files in `site/`.

[GitHub Pages](https://fasths-lang.github.io/FastHs/) serves the root of the `gh-pages` branch. Edit `site/` on the source branch. Once the tested changes are committed and pushed, use a full clone to publish that directory alone.

~~~sh
git subtree push --prefix=site origin gh-pages
~~~

Check the Pages deployment in Actions and load the published examples at the project URL. Keep asset paths relative so the site also works below `/FastHs/`.
