# FastHs design builds

Use the front end to check interfaces before their bodies exist. Human-reviewed composition stays in ordinary FastHs. The graph is a generated view of that source.

[Open the interactive 3D example](https://fasths-lang.github.io/FastHs/design.html). Compare the two inputs to `toneMap`. Both have type `Linear`, but one bypasses the denoising step. Select an edge to inspect the connection.

Build FastHs first and keep the tool directory beside the compiler. The design client needs Python 3.10+. For a full example with Clang and verification dependencies installed, run `make design-demo` or `python -B examples/design/run.py` on Windows. Open `build/spec-design/Interface.html` to assemble a sketch, `Delivery.html` for the checked composition, `Compare.html` to compare a one-edge change in 3D and `Exposure.html` for a scalar proof. The [VS Code command](../editors/vscode/README.md) opens a review for a saved file.

```sh
bin/fhs design check examples/design/Render.fhi --port=Render.toneMap#1
bin/fhs design compose examples/design/Render.fhi --draft examples/design/wiring.json
bin/fhs design graph examples/design/Delivery.hs --entry=final --html build/review.html -o build/design.json
bin/fhs design conform examples/design/Render.fhi examples/design/Render.hs
bin/fhs design build examples/design/Main.hs -o build/demo
bin/fhs design task build/design.json Render.denoise
bin/fhs design rewire examples/design/Delivery.hs --entry=final --to=Delivery.final/return#1 --from=Delivery.final/let:raw
```

- `.fhi` files support monomorphic first-order signatures and abstract nullary data declarations. In design mode the interface takes precedence over its sibling implementation. The design builder attaches missing signatures and seals implicit exports in a temporary copy. Explicit exports must match. The ordinary compiler keeps its original `.hs` lookup rules. Use `design build` to enforce pairing. CPP, literate sources, sidecar policies and extra link inputs are outside this build profile.
- `graph` distinguishes declarations, call sites, parameter positions and source locations. Only direct, fully applied, straight-line composition is expanded. Higher-order calls, unexpanded library code, recursion and branches can leave unknown provenance. `compose` type checks a sketch and optionally creates a new `.hs` with `-o`. `rewire` reruns the compiler on a proposed single local argument change and returns a patch without editing the original file.
- Preserve an approved graph outside candidate control. Use `check --against approved.json --gate` with the same module and entry, or `diff approved.json candidate.json --gate`. Exit 2 requests review for drift, lost implementations or unknown sources. `--with-implementations` checks the full implementation closure. `--ready` additionally requires complete wiring and current evidence for explicitly listed jobs.
- `test` builds and runs trusted programs against named cases. `prove` runs the existing verifier on one scalar export. See [the example runner](../examples/design/run.py) for exact arguments. Test records describe scenarios and make no claim about code coverage. Evidence tracks project sources, compiler and specification hashes. Run it in trusted CI with pinned dependencies and supply the plan and baseline independently. Reports are unsigned. Review pages can contain source excerpts and case data.

Run `make test-design` for CLI regressions and `make test-design-editor` with Node for the editor adapter. For `make test-design-web` make `playwright-core` available to Node and point `CHROMIUM_PATH` at a local Chromium browser.
