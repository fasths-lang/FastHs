# Serena Integration for FastHs (`fhsls`)

`bin/fhsls` implements the exact LSP 3.17 capabilities that [Serena](https://github.com/oraios/serena) (`solidlsp`) relies on for LLM symbol indexing, semantic code search, and safe symbol-level editing:

| Serena Tool | `fhsls` LSP Method | Notes |
|---|---|---|
| `get_symbols_overview` | `textDocument/documentSymbol` | Hierarchical `DocumentSymbol` tree (`data` -> constructors/fields, `class`/`instance` -> methods, functions -> `where` helpers) |
| `find_symbol` (`include_body=True`) | `workspace/symbol` + `textDocument/documentSymbol` | Exact full-body `range` (signature + all clauses + `where` block) and strict `selectionRange ⊆ range` |
| `find_referencing_symbols` | `textDocument/references` | Scope-aware, token-accurate cross-file references (skips comments/strings, resolves qualified aliases like `M.lookup`) |
| `replace_symbol_body` | `textDocument/documentSymbol` | Clean 0-based UTF-16 ranges matching exact declaration boundaries |
| `rename_symbol` | `textDocument/rename` | Cross-file `WorkspaceEdit` preserving module qualifiers (`M.old` -> `M.new`) |
| Go-to-definition / Hover | `textDocument/definition`, `textDocument/hover` | Resolves local, workspace, and built-in `lib/` standard library definitions |

## Setup with Serena

1. Build `bin/fhsls`:
   ```sh
   make bin/fhsls
   ```
2. Expose `fhsls` on `PATH` (or set `FHSLS_PATH=/path/to/FastHs/bin/fhsls`).
3. **Option A — Use as Haskell LSP directly**:
   Point Serena's Haskell language server command (or `haskell-language-server-wrapper` shim) to `fhsls --stdio`.
4. **Option B — Native `FastHsLanguageServer` backend**:
   Copy [`fasths_language_server.py`](fasths_language_server.py) into Serena's `solidlsp/language_servers/` and register it under `Language.FASTHS` (or override `Language.HASKELL`), then copy [`project.yml.example`](project.yml.example) to `.serena/project.yml`.

## Quick Protocol Self-Check

You can verify `fhsls` speaks valid LSP over stdio in 1 second:
```sh
./bin/fhsls --version
```
