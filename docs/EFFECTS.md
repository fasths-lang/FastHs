# Explicit effects

Try [Effect rows in the playground](https://fasths-lang.github.io/FastHs/playground.html#example=effects).
In [Rows.hs](../examples/effects/Rows.hs), `square` returns an action with an empty row.
The `report` function adds `Console` so it can print the result. Expand **What if we
remove Console?** to see the compiler reject the same program with an empty row on `main`.

An effect signature records which operations an action may use. In [PrintFile](../examples/effects/PrintFile.hs), reading the file and writing to the console require distinct capabilities. Try removing the file permission while keeping the read. Check the compiler's diagnostic before running a modified program.

~~~sh
bin/fhs -O2 examples/effects/PrintFile.hs -o build/print-file
~~~

## Migrating from IO

Unrestricted `IO` is deprecated. Compile an old module with `bin/fhs --allow-io Main.hs`
while migrating it. This switch emits a warning. It applies to the compilation
including imported source modules. The compiler's installed library can still
implement the primitives behind an explicit row. An earlier include directory
does not receive that privilege.

Replace `main :: IO ()` with `main :: Effect [] ()` for an empty action,
`Effect [Console] ()` for terminal output, or `Effect [Console, State] ()`
for an action that also manipulates a local reference. The empty row still
describes an action. Use [function budgets](RESOURCES.md#function-budgets)
to constrain its Region usage. The IO switch leaves the pure function default
and all explicit contracts intact.

## Composing rows

`Effect [FileSystem, Console] a` admits both effects. A wrapper of type `Effect e a -> Effect [Console, e] a` adds console access to the caller's row. In a conditional the declared row must account for actions reachable through either branch. Narrow the interface by moving the action that needs the extra capability into its caller.

## Row predicates

Public signatures can constrain a polymorphic row variable while keeping the caller's exact row in the result:

~~~haskell
runStep :: Subset e [Clock, State] => Effect e a -> Effect e a
runStep action = action

withoutNetwork :: Lacks Network e => Effect e a -> Effect e a
withoutNetwork action = action

logThen :: Has Console e => Effect e a -> Effect e a
logThen action = putStrLn "start" >> action
~~~

Each predicate is kind-checked against kind `Row` and solved at compile time without runtime checks or class dictionaries:

- `Subset r1 r2` requires every capability permitted by `r1` to be permitted by `r2`. Passing an empty action `Effect [] a` through `runStep` keeps the empty result row `Effect [] a`, while a `Network` action is rejected.
- `Lacks Cap r` requires the capability `Cap` to be absent from `r`. Unrestricted `IO` and an unconstrained rigid tail variable `e` cannot satisfy `Lacks Cap`.
- `Has Cap r` states that `r` permits `Cap`. It makes no claim that an operation actually runs.

### Entailment rules and inference limits

- **Upper bounds do not grant membership.** A signature with only `Subset e [Clock, State] => Effect e a -> Effect e a` cannot introduce a `Clock` operation directly into `Effect e a`, because `e` may be instantiated to `[]`. Adding `Has Clock e` makes introducing `Clock` valid.
- **Upper-bound intersection and exclusion narrowing.** Multiple `Subset` bounds on the same row variable intersect (`Subset e [Clock, Console]` and `Subset e [Clock, State]` entail `Subset e [Clock]`). Combining `Subset e [Clock, Network]` with `Lacks Network e` also entails `Subset e [Clock]`. A closed `Subset e [Clock, State]` entails `Lacks Network e`, while `Lacks Network e` alone remains open-world and does not entail a closed `Subset`.
- **Transitivity and monotonicity.** Given `Subset e f`: `Subset f [Clock, State]` entails `Subset e [Clock, State]`, `Has Clock e` entails `Has Clock f`, and `Lacks Network f` entails `Lacks Network e`.
- **Contradictions and ambiguity.** Contradictory contexts such as `(Has Network e, Lacks Network e)`, `(Has Network e, Subset e [Clock, State])`, `Has Console [Clock]`, or `Lacks Console [Console]` are rejected at the signature. Constraint variables that do not appear in the signature type are rejected as ambiguous.
- **Rigid explicit signatures and local inference.** Row variables in explicit top-level or local signatures stay rigid and require explicit constraints to discharge callees' obligations. Unsigned functions generalize inferred `Subset` and `Lacks` constraints on provisional row parameters that reach the result, and intersect closed upper bounds on pure callback parameters.
- **No instance dispatch.** Row predicates cannot appear on `data`, `newtype`, `class`, or `instance` declarations, and cannot be declared as user classes or given user instances.

## Named capability policies

Declare a reusable capability set as a kinded row alias using `type Name :: Row = [...]`:

~~~haskell
module Policies (ComputeAllowed, PureOnly) where

type PureOnly :: Row = []
type ComputeAllowed :: Row = [Clock, State]
~~~

Use the policy name directly with `Subset` or inside `Effect`:

~~~haskell
import Policies
import qualified System.Time as T

runNumericStep :: Subset e ComputeAllowed => Effect e a -> Effect e a
runNumericStep action = action

stepAccumulator :: Ref Int -> Effect ComputeAllowed Int
stepAccumulator cell = do
  n <- readRef cell
  t <- T.getMonotonicNs
  let next = n + (t `rem` 7)
  writeRef cell next
  return next
~~~

Named row aliases resolve across modules, support alias composition (`type LoggedCompute :: Row = [Console, ComputeAllowed]`) and parameterized row aliases (`type WithConsole e :: Row = [Console, e]`), and check unknown labels, cycles, and kind errors at their definitions. Ordinary list types such as `[Int]` or `[Clock]` (with `System.Clock.Clock`) and ordinary `type` synonyms without `:: Row` keep their existing meaning.

Whole-row allowlist checking via `Subset e Policy` lowers to the same subset obligation as the expanded row and erases to identical MIR and LLVM. An unconstrained tail variable `e` cannot establish `Subset e Policy`; a constrained tail such as `Subset e [Clock]` satisfies `Subset e ComputeAllowed` without forcing `e` to equal `[Clock, State]`.

## Diagnostics

When a row check or row predicate fails, the compiler reports `effect mismatch` with the declared row or policy name, the required row, the missing or forbidden capability (or unresolved row variable), source locations distinguishing the contract from the offending use, and a short deterministic call chain (for example `main -> runStep -> loadConfig -> readFile`). For foreign imports, primitives, or library operations whose implementations are outside user code, the chain stops at the declared contract. Rejected builds emit no IR.

## Trust boundaries and `System.Clock` limits

The [language reference](LANGUAGE.md#explicit-effects) covers type synonyms, signatures, instance restrictions and interaction with `IO`. Row checking happens before specialization, and MIR verification rechecks concrete operations against the declared bounds before and after optimization. Rows are erased and impose no runtime authorization boundary.

Note that [System.Clock](../lib/System/Clock.hs) uses the same `Clock` capability for both the host clock (`realClock`) and virtual clocks (`virtualClock`, `sample`, `advance`, `setWall`). Admitting `Clock` in a named policy such as `ComputeAllowed` therefore cannot by itself prove deterministic replay. Foreign calls, untyped inputs, runtime failures, allocation budgets, blocking, and stack bounds keep their independent checks. See [the application profile](../qa/profile/README.md) for restrictions on critical entry points.
