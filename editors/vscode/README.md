# FastHs VS Code Extension (`fhsls`)

Provides native Language Server (LSP 3.17) code navigation and editing in VS Code powered by `bin/fhsls`:

- **FastHs: Open Design Review** opens a local, offline review of a saved `.fhi` or `.hs` file. Select a function name to set the entry. Requires a built FastHs tree. See the [design guide](../../docs/SPEC_DESIGN.md).

- **Go to Definition** (`F12`) — local `where` helpers, top-level bindings, constructors, record fields, `import` modules, qualified `M.foo`, and built-in `lib/` standard library
- **Find All References** (`Shift+F12`) — scope-aware, token-accurate cross-file search
- **Hover** — type signatures, module provenance, and attached doc comments
- **Outline & Breadcrumbs** (`Ctrl+Shift+O`) — hierarchical `DocumentSymbol` tree
- **Workspace Symbols** (`Ctrl+T`) — fast fuzzy search across all `.hs` files
- **Autocomplete** — module imports, qualified `M.` members, in-scope symbols & keywords
- **Format Document** (`Shift+Alt+F`) — powered directly by built-in `fhsfmt`
- **Rename Symbol** (`F2`) — cross-file workspace rename
- **Live Diagnostics** — unclosed strings/comments and delimiter balance checks

## Quick Setup

1. Build `bin/fhsls` from the FastHs repository root:
   ```sh
   make bin/fhsls
   ```
2. Install VS Code client dependency inside `editors/vscode`:
   ```sh
   cd editors/vscode
   npm install
   ```
3. Either press **F5** in VS Code with `editors/vscode` open (Extension Development Host), or symlink into VS Code's extensions folder:
   ```sh
   ln -s "$PWD" ~/.vscode/extensions/fasths-vscode
   ```
4. Optionally configure `"fasths.serverPath"` in VS Code settings if `bin/fhsls` is not inside the opened workspace or on `PATH`.

## Breakpoints and sampling

Build `bin/fhs` too. Set `fasths.fastHsDir` to the absolute checkout path when the server is outside its usual location. Set `fasths.python` if Python 3 is outside your PATH.

1. Open a saved `.hs` program and run **FastHs: Compile and Open MIR**. The command leaves the O0 dump and LLVM file in a fresh temporary directory.
2. Set a breakpoint on an executable line of the dump. Use the FastHs MIR launch configuration with that `.mir` tab active. For a program reading one integer, add this entry to the workspace's `launch.json` configurations array.

   ```json
   {
     "type": "fasths-mir",
     "request": "launch",
     "name": "Inspect FastHs MIR",
     "program": "${file}",
     "inputs": [3]
   }
   ```

3. Inspect the stack and locals, step, or continue. After editing the source, generate a new dump. Breakpoints use dump line numbers.
4. Run **FastHs: Sample MIR Hotspots** on the saved dump and enter space-separated integers. The report includes per-function counts and the raw wall-clock samples. A short execution may end before the first sample.

The adapter runs the [MIR interpreter](../../qa/mir_model.py) on its supported subset. Sampling includes interpreter cost and scheduling delays. It gives no native instruction timings or Haskell source line mapping.

From the repository root run `python3 -B tests/debug_adapter.py`. For the extension integration test, use an isolated VS Code Extension Development Host with this directory as `--extensionDevelopmentPath` and its `integration.js` as `--extensionTestsPath`. Use a fresh trusted test directory containing only `.vscode/settings.json` with absolute paths for `fasths.fastHsDir` and `fasths.serverPath`. The test creates its own modules, applies a workspace rename, launches a debug session and saves `integration.log`, `hot.mir` and `hot.json`.
