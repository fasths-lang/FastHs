# Programs indexed by values

Start with [the language rules](LANGUAGE.md#native-dependent-types). FastHs represents selected facts about values in types. A program can expose a length, quantify over it, or hide it inside a package. At a runtime boundary, validate the dimension before using a more precise type.

## First experiment

~~~sh
bin/fhs -O2 examples/dependent/Dot.hs -o build/dot
make test-dependent
~~~

Read [Dot](../examples/dependent/Dot.hs) to see where the two dynamic lengths meet. A function that takes two vectors of the same length cannot assume that two independently read lengths agree. Carry the witness into the branch that establishes equality. [Frames](../examples/dependent/Frames.hs) uses an additional format index. [Static](../examples/dependent/Static.hs) shows a closed type family.

## What to test

| Change | Starting example | Boundary to check |
|---|---|---|
| Infer local contracts | [Recursive component](../tests/ok/dependent_scc.hs) · [Branch join](../tests/ok/dependent_branch_join.hs) | Facts must hold along every returning path. |
| Prove arithmetic | [Nested division](../tests/ok/dependent_nested_div.hs) · [Congruences](../tests/ok/dependent_congruence.hs) | Check signs, divisor restrictions and representation limits. |
| Transform a loop | [Affine views](../tests/ok/dependent_affine_views.hs) · [Zip](../tests/ok/dependent_zip.hs) | Aliasing and dependence checks still apply. Include overlapping views and odd tails. |
| Evaluate at compile time | [Higher-order functions](../tests/ok/dependent_functions.hs) · [Recurrences](../tests/ok/dependent_certificate.hs) | Check all bases and the induction step. |

The [feature tour](FEATURES.md#effects-and-dependent-types) links to additional positive fixtures. [Compiler tests](../tests/dependent.py) include rejections, and [differential tests](../tests/dependent_differential.py) check actual evaluations. A rejected constraint may be beyond the supported solver fragment. Indexed interfaces do not validate raw foreign data or arbitrary forged representations.
