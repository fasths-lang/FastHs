# Compiler mutation and scalar translation checks

Build `bin/fhs` and `rt/fastrt.o`, then run from the repository root with matching LLVM tools on PATH.

```sh
python3 -m pip install z3-solver==4.13.3.0
python3 -m unittest discover -s qa/mutation
python3 qa/mutation/run.py --require-z3 --report build/qa/mutation.json
```

Add `--require-alive2` when the gate requires Alive2. Point `ALIVE_TV` at a compatible standalone `alive-tv`. Override `FHS`, `CLANG`, `OPT` or `LLVM_EXTRACT` for versioned tools. A mandatory unavailable prover returns status `pending` and exit 2. An optional missing tool has its own pending result. A counterexample on the intended transformation or a missed negative control fails the run.

Each entry in `mutants.py` changes one source site in a private copy of the compiler modules. The runner builds the selected verifier and lowering functions with the current FastHs compiler. The unmodified probe must accept a frame exactly at budget, reject invalid MIR, and execute the tail swap and recursive-list order checks correctly. A mutation counts as detected only for its exact expected diagnostic and exit status. Compile errors, stale edit sites, timeout and unexpected termination fail the gate. The denominator covers only this reviewed set of non-equivalent edits. Probe binaries are disposable and their hashes are retained.

The runner extracts two branch-free scalar kernels from verified LLVM IR. It optimizes each isolated function at O2 and verifies it again. The Z3 checks compare each version of `Arithmetic.mix` and the replay fixture `Zero.step` with `5*x + y` and `33*x + y` respectively over all pairs of 64-bit inputs, with modular arithmetic. The parser accepts only a narrow instruction subset. Alive2 checks LLVM refinement of the extracted function. Both validators must detect a one-bit output change. These results assume correct extraction, the stated wrapping semantics, the checker implementations and solvers. They do not establish correctness of other specializations, the export bridge, arbitrary LLVM, or machine code.

## Reproducing the quantified checks

The candidate uses LLVM 19.1.7 with exceptions, RTTI and assertions enabled, Alive2 commit `84041960f183aec74d740ff881c95a4ce5234d3d`, and Z3 4.13.3. The stock solver timed out on the quantified value checks. A bounded instantiation patch is provided for that exact Alive2 revision. Apply it in a separate clean checkout of Alive2. Build LLVM with `-DLLVM_ENABLE_EH=ON -DLLVM_ENABLE_RTTI=ON -DLLVM_ENABLE_ASSERTIONS=ON` and point `LLVM_DIR` at its CMake package. Use the same C++ standard library in both builds.

~~~sh
test "$(git -C "$ALIVE_SRC" rev-parse HEAD)" = 84041960f183aec74d740ff881c95a4ce5234d3d
test -z "$(git -C "$ALIVE_SRC" status --porcelain)"
git -C "$ALIVE_SRC" apply "$PWD/qa/mutation/alive2-quantified.patch"
cmake -S "$ALIVE_SRC" -B "$ALIVE_BUILD" -G Ninja -DCMAKE_BUILD_TYPE=Release \
  -DLLVM_DIR="$LLVM_DIR" -DBUILD_LLVM_UTILS=ON
cmake --build "$ALIVE_BUILD" --target alive-tv
export ALIVE_TV="$ALIVE_BUILD/alive-tv"
python3 qa/mutation/run.py --require-alive2 --require-z3 --report build/verified-mutations.json
~~~

The patch retains each original universal formula and conjoins instances of its body obtained by simultaneous substitution of free bit-vector constants of the same sort. Universal elimination implies each instance. At most four variables and three terms are considered, so there are at most 81 instances. Larger formulas retain their original solver behavior. This solver policy joins the trusted base. The report binds the actual verifier executable by SHA-256. Stock Alive2 can also be used when it discharges every obligation.

A separate i4 control runs both directions of `add x,x` and `mul x,2`. All concrete inputs agree, but two uses of `undef` may differ. The latter can refine the former. The reverse must fail with an explicit undef witness. Both outcomes, the same verifier image, and the two kernel-specific one-bit rejections are mandatory for release. Timeout, unknown, and missing results never count as a proof.
