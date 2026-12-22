# FastHs Playground

Open the [online playground](https://fasths-lang.github.io/FastHs/playground.html) or use
**[site/playground.html](../site/playground.html)** from a downloaded
checkout in a browser with WebAssembly and BigInt support. GitHub's file
viewer displays the HTML source. No account, build, server or network
connection is needed for the examples.

1. Start with **Fibonacci**, input 20 and **-O2**. Expect 6765. Find
   `loop_head` in LLVM IR and compare the x86-64 assembly.
2. Select **-O0**. The compiler could not bound native recursion. It kept
   the IR and refused to publish an executable. There is no Run action
   or assembly for this configuration.
3. Choose **Limit 64**, then **Limit 4**. The first produces 6765. The
   second reaches its runtime guard. Try inputs 4 and 5 to see the boundary.
4. Compare the two builds of **Weighted sum** or **Collatz maximum**.
   Click a stack bar to switch builds. Use Ctrl+Enter or Cmd+Enter to run.

## Explore the effect system

Open [Effect rows](https://fasths-lang.github.io/FastHs/playground.html#example=effects).
Input 12 prints 144. Follow the three signatures in [Rows.hs](../examples/effects/Rows.hs).

- `square` has an empty effect row. Its action needs no console access.
- `report` accepts a task with any row `e`. It keeps that row and adds
  `Console` for `printInt`.
- `main :: Effect [Console] ()` covers both `readInt` and the call to `report`.

All four examples declare the same row on `main`. Expand **What if we remove
Console?** to see the compiler diagnostic recorded for that example with
`main :: Effect [] ()`. The source, executable and stack report still refer
to the accepted signature. The [effect guide](EFFECTS.md) explains how rows
compose and where the checks apply.

## What runs where

The static page runs a prebuilt WebAssembly module with a new instance on
every run. The input is an integer in the displayed example's range.
There is no browser compiler or remote execution service. The page uses
no external scripts, telemetry or remote assets. Over HTTP, **Copy link**
includes just the example, build name and input in the URL fragment.
From a local file it copies only the fragment, without a local path.

The report records the Linux x86-64 build. Its hashes refer to the source,
original IR and native candidate. The temporary output path is omitted.
Assembly shows just the program functions from that linked binary. The
stack charts show static upper bounds, excluding host headroom. See
[the assumptions](../README.md#when-is-stack-overflow-impossible).
The native certificate does **not** cover the browser module, the compiler
itself, the browser stack, termination or arbitrary runtime behavior.

The builder checks the native publication decision and hashes before
retargeting that same IR with Clang and wasm-ld. The four included
integer programs use a minimal set of imports for startup,
integer I/O, flush and panic. This small adapter does not port the 64-bit
FastHs runtime to wasm32. The example sources and the LLVM IR are shared
between builds. Code generation, the ABI and the stack are different.

## Preview or distribute

From the repository root, serve the site for local testing or create a
single offline file with Python 3.9+. Neither command invokes the compiler.

~~~sh
python3 -m http.server 8713 --bind 127.0.0.1 --directory site
# Open http://127.0.0.1:8713/playground.html
~~~

~~~sh
python3 tools/playground.py --standalone FastHs-Playground.html
~~~

For a static host, keep `playground.html`, `playground.css`,
`playground.js`, `playground-data.js` and `mark.svg` together. A content
security policy must permit WebAssembly instantiation. The standalone
file also uses inline scripts and styles.

## Edit source locally

On a Linux x86-64 development machine, first build FastHs, then install the
WebAssembly linker and Playwright as described [below](#rebuild-and-test).
With a graphical desktop, launch a fresh Chromium window from the repository root.

~~~sh
build/playground-env/bin/python tools/playground.py --edit
~~~

Select **Edit source**. In Fibonacci, replace `printInt (fib n)` with
`printInt (2 * n + 1)`, then **Compile and run**. Input 20 gives 41.
Change `[Console]` to `[]` and compile again to reproduce the type error.
Restore `[Console]` to run your program again.
Inspect the new IR, assembly and report. Reuse the module with different
inputs, or choose **Save file** in the source view to keep the edit.
The local draft is held in memory. Closing or reloading the page discards it.

Use **only your own trusted programs**. This tool invokes your local
compiler and linker. It provides no compiler sandbox. It accepts a single
source file up to 16 KiB, with no imports, FFI or preprocessor directives.
Use at most one `readInt` and exactly one `printInt`. Code that needs more
runtime services can fail at WebAssembly link time. Compilation uses a
private Playwright binding restricted to the local page's main frame.
It opens no HTTP port. The editor never executes the generated native file.
The browser runs the WebAssembly module in a worker with a two-second timeout.

## Rebuild and test

To regenerate the examples, build FastHs on Linux x86-64 and install a
Clang with the wasm32 backend and a compatible wasm-ld on PATH. Set
`WASM_LD` to the linker path if needed. No WASI SDK is required.
The compiler, LLVM and linker versions affect the generated bytes.
Inspect the changes to the reports and run the browser tests before committing.

~~~sh
python3 tools/playground.py
python3 tools/playground.py --check
python3 tests/test_playground.py Snapshot
~~~

The last command checks the checked-in source, IR and evidence using just
Python. The full differential test additionally needs FastHs, Playwright
for Python and Chromium. Install Playwright in a disposable environment.
To use an existing Chromium, set `CHROME` to its executable instead of
running the install command for the browser.

~~~sh
python3 -m venv build/playground-env
build/playground-env/bin/python -m pip install playwright
build/playground-env/bin/python -m playwright install chromium
build/playground-env/bin/python tests/test_playground.py -v
~~~

The suite builds the native programs again, checks the identity of each
published image and compares the actual Linux and WebAssembly results
with independent Python answers. It also tests refusal, panic, file
download, shared state, stale inputs and phone layouts.
