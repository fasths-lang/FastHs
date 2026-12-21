# Native stream replay

Run with a freshly built Linux compiler, Clang and a compatible LLVM `opt`.
Choose a fresh destination for each executable.

```sh
python3 -m unittest discover -v -s qa/replay
python3 qa/replay/run.py --events 100000000 --seconds 0 \
  --report build/replay.json --keep-executable build/replay.bin
sha256sum build/replay.bin
```

The report binds the FastHs input and compiler, original LLVM IR, instrumented
IR, C replay harness and executed binary. The printed digest must equal
`artifact_sha256`. The executable runs an independent C oracle and the two
instrumented FastHs entries. Its measurements apply to this harness. The
separate [application verifier](../profile/README.md) checks a different
ELF built from the same original LLVM IR. Use [the full gate](../README.md)
for admission and uninterrupted soak evidence.
