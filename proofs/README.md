# Soundness of the shape calculus, in Lean

A machine-checked proof that a well-typed program, called with arguments that meet a function's signature,
never reaches a shape error, and that what it returns has the declared shape. The calculus is the core of the
checker: dims and lists of dims as variables, bodies checked once for every caller, `requires`, `ensures` and
existentials, `if`, loops whose arrays grow, `break`, `continue`, recursion, tuples and lists of arrays.
[`writeup/theory.pdf`](../writeup/theory.pdf) presents it, and says how it relates to the checker.

## Checking it

It needs only Lean, at the version in `lean-toolchain` (4.37.1), and no libraries. With
[elan](https://github.com/leanprover/elan), or with that release of Lean unpacked and on the `PATH`:

```sh
cd proofs && lake build
```

To leave the machine as it was, set `ELAN_HOME` to a temporary directory before installing elan. The build
writes only to `proofs/.lake`.

There's no `sorry` and no added axiom. `ShapeCalculus/Axioms.lean` prints what the theorems depend on, and the
build fails if it's ever more than Lean's own `propext`, `Classical.choice` and `Quot.sound`.

## Files

| File | What it has |
|---|---|
| `Syntax.lean` | Dims, shapes, facts and types; their meaning; substitution, scoping, and their lemmas |
| `Semantics.lean` | Programs, the small-step machine, and that it's never stuck (`progress`) |
| `Typing.lean` | The oracle, the typing rules, and what's assumed of a stub (`Conforms`) |
| `Soundness.lean` | `soundness` |
| `Matching.lean` | Matching parameters against arguments, as a function that backtracks over spreads; the call rule that uses it |
| `ListFns.lean` | Indexing, `Drop` and `SetAt` of shapes with list variables; broadcasting |
| `Inference.lean` | Inferred preconditions: the last round's check is enough |
| `Examples.lean` | Primitives proved to conform; two programs proved well-typed; two wrong signatures that the checker once accepted, and that no solver can justify |

## What it assumes

These are hypotheses of the theorem, not axioms:

- **The solver** (`Oracle.sound`): what it proves from some facts is true wherever they are.
- **The stubs** (`Conforms`): a library function accepts whatever its signature does, and returns what it says.

The theorem is about the calculus. It isn't about the OCaml code, Z3, the Python frontend, or the shipped stubs.
