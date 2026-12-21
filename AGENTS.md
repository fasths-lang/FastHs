# FastHs contributor requirements

- Use English for documentation, user interfaces and explanations. Preserve data in internationalization tests.
- On WSL, never invoke Windows PowerShell directly or via tools or child processes without explicit permission. This includes `powershell.exe` and Windows `pwsh.exe`.
- Add or update automated tests or reproducible proofs for every change. Cover new behavior and important boundaries. Fixes must include a regression for the original failure.
- For changes under `src/`, add corresponding Z3 obligations in `tools/z3_verify/`. Changes to MIR optimizations or code generation also need soundness arguments and translation validation on the before/after LLVM IR. Before committing, run `make z3-coverage-check` (including `python3 tools/z3_verify/run_all.py --audit`) and `make bootstrap-check test`. Require complete coverage of compiler modules, top-level definitions, MIR passes and IR opcodes, with zero failed queries. Never commit unproved compiler changes.
- Run the relevant checks before committing. State what passed and which platforms or paths remain untested.
- Commit each independently validated task separately, push to the corresponding branch and verify the remote commit. Preserve unrelated local work. If the push fails, report the local commit and remote state.
