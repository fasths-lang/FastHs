# Differential checks

Build with `make`. Use a matching LLVM `opt` and Clang, a 64-bit GHC and Python 3.9 or newer. Set `OPT`, `CLANG`, `FHS` or `GHC` to select executables.

```sh
python3 -m unittest discover -s qa/semantics
python3 qa/semantics/run.py --seed 419 --valid 24 --negative 40 --parser 280 \
  --require-ghc --out build/qa/semantics.json
```

Use `--workers 3` to run up to three cases concurrently. The default is one worker and the supported range is 1–4. Each worker has a separate directory. Only the coordinator writes evidence, in source order. If a case fails, only the successful prefix contributes to the counts. The runner cancels queued cases and saves failures from running cases before exiting. With native GHC batching, workers finish the current batch before its executable is replaced.

For local screening, add `--ghc-batch-size 32` to share native GHC compilation. This option requires a working GHC and native linker. It accepts groups of 2–128 cases with a shorter final group. Each compatible entry runs as a separate process with its original input, exit code, streams and timeout checked individually. The generated FastHs programs, upstream fixture and strict trap exclusions stay unchanged. The default runs GHC individually with `-e main`.

Compare the report's `digest` and `ghc.observations_sha256` across modes for an identical seed and shard. The latter hashes each compatible index, input, exit code, stdout and stderr in order. Each native batch checks that an invalid selector exits with 73 and no output. A failed native build keeps the batch source and inputs and blocks the campaign. Missing required GHC coverage, including a shard with only strict traps, yields Pending.

The release counts can be distributed across workers. For instance, run the following once per `SHARD` from 0 through 31 on identical checkouts with the same toolchain. Each index belongs to exactly one shard. An incomplete set cannot establish the totals.

```sh
python3 qa/semantics/run.py --seed 419 --valid 100000 --negative 100000 --parser 1000000 \
  --require-ghc --shards 32 --shard-index "$SHARD" --out "build/qa/semantics-$SHARD.json"
```

Each generated program is a typed AST. The interpreter in `model.py` and the concrete syntax emitter in `render.py` consume it separately. The interpreter models signed wrapping, truncating division, IEEE arithmetic, small ADTs and matches, specialized polymorphic and overloaded calls, bounded recursion, captured functions, strict list pipelines, scoped references and catchable IO errors. Explicit binds delay the construction of the next IO action. Separate tests use strict `(>>)` to evaluate both arguments first. The differential checks compare exit code and both byte streams as UTF-8 text with CRLF normalized. Alternate expressions in a program exercise branch inversion, beta reduction and materialization barriers. They contribute no additional program count.

The model assumes Python IEEE binary64 operations and rounds binary32 results through `struct`. NaN payloads are ignored. The GHC adapter uses IORef and erases safe, adequately sized regions. Strict trap cases have no lazy GHC oracle. All 36 lines of the existing upstream-derived compatibility fixture have FastHs goldens. The GHC comparison excludes its four nonfinite and signed-zero Rational conversions (lines 28–31). These checks cover the generated subset. They establish no proof about arbitrary source, termination, allocator capacity, ABI or memory safety.

Valid comparisons require O0, O1 and O2 plus LLVM verification of every emitted module. A deliberately invalid PHI checks verifier operation. Negative programs require the predicted diagnostic and exit code 1. Parser cases check accepted declaration summaries and precise rejections for malformed terms. The report includes per-feature syntactic incidence, literal-normalized source shape counts and a digest of the ordered cases. Shape counts from different shards can overlap. GHC availability is mandatory with `--require-ghc`. Exit 0 only covers the requested local shard, 1 records failure, and 2 indicates incomplete verification or invalid arguments.

On failure, the adjacent `*.failures` directory retains source, inputs, the model result and reduced examples. The reducer keeps only changes that reproduce the same failure class at the same stage, with at most 40 trials or two timeout replays. To reproduce the original from an index, rerun the same seed with the affected count set to `index + 1`, all other counts zero, `--shards` set to `index + 1`, and `--shard-index` set to `index`.
