# Soundness of the shape calculus, in Lean

A machine-checked proof that a well-typed program, called with arguments that meet a function's signature,
never reaches a shape error, and that what it returns has the declared shape. The calculus is the core of the
checker: dims and lists of dims as variables, bodies checked once for every caller, `requires`, `ensures` and
existentials, `if`, loops whose arrays grow, `break`, `continue`, recursion, tuples and lists of arrays.
[`writeup/theory.pdf`](../writeup/theory.pdf) presents it, and says how it relates to the checker.

## Checking it

It needs only Lean, at the version in `lean-toolchain` (4.37.1), and no libraries. `scripts/get-lean.sh` puts that
release in `proofs/_lean` and changes nothing else. `scripts/test.sh` uses it to build the proofs and to confirm the
examples, and so does every landing. By hand, with that release or [elan](https://github.com/leanprover/elan) on the `PATH`:

```sh
cd proofs && lake build
```

The build writes only to `proofs/.lake`.

There's no `sorry` and no added axiom. `ShapeCalculus/Axioms.lean` prints what the theorems depend on, and the
build fails if it's ever more than Lean's own `propext`, `Classical.choice` and `Quot.sound`.

## Confirming a program

The build also makes `confirm`, which checks a program again, in Lean:

```sh
cd frontend
python -m shapecheck --dump-ir ../examples/pass/decode.py > program.json
../checker/_build/default/bin/shapecheck.exe --derivation program.json > derivation.json
../proofs/.lake/build/bin/confirm program.json derivation.json
```

```
decode: yes (129 obligations, 7 left to Z3), given 1 <= prompt_len, 1 <= model.vocab, ...
nucleus: yes (6 obligations, 0 left to Z3)
...
```

It reads the program that the frontend sent, and not OCaml's account of it. From the derivation it takes only hints:
which overload a call takes, which branches can't run, whether to go on separately after an `if`, and how much
each array grows in an iteration. It works out the substitutions, joins and invariants from these, and generates every
obligation itself. So a wrong hint, or a rule that the OCaml code gets wrong, makes an obligation that's false. The answers are

- **yes**: the body has its signature, by the theorem `confirm_sound`, if Z3 is right about the obligations left to it. By
  `confirmed` a call can't go wrong, as long as what it calls is right too. *given* lists the `requires` that the checker inferred, which
  callers have to prove. *if f is right* names a function of the program that it calls and that isn't confirmed.
- **no**: a step doesn't check. The program may still be fine: it's a hint that doesn't lead to a derivation, or a guess
  that this doesn't make.
- **not covered**: it has something that isn't modelled here, and the reason.

It exits with 0 if every answer is yes, 1 if one isn't, and 2 if it can't read its input. `--smt FILE` keeps the
questions for Z3, each with its facts and its goal, and `--verbose` prints them under each function. `--json` prints a line for each function.
`--z3 PATH` says which Z3 to run.

`examples.py` runs all this for the examples, and is the list of what isn't confirmed.

### What a derivation has

`shapecheck.exe --derivation` adds a `derivation` to its output, with an entry for each function: its `name`, whether
it's `ok`, the `inferred` requires, what's `assumed`, and its `steps`, in the order that the body is walked:

| Step | |
|---|---|
| `["over", k]` | the call takes overload k, from 0. Only where there are several |
| `["if", split, a, b]` | the steps of each branch. If `split`, what follows is checked after each branch, and its steps are in both |
| `["loop", peeled, carried, a, b]` | how each carried local changes in the first iteration and in the others, whether the first is checked by itself, and the steps of each |
| `["dead"]` | this can't run |

A change is `["keep"]`, `["int", d]`, `["dims", [d, ...]]` or `["tuple", [change, ...]]`, where `d` is a number, or `[x, k]` for the
k-th dim of the local `x` before the loop.

### What's trusted

These are outside the proof, so a mistake in one could make a wrong yes:

- `Confirm/IR.lean`, which reads the program;
- `Confirm/Elab.lean`, which translates it to the calculus. It adds asserts for what the checker takes on trust: that an instance's
  ints meet its constructor's `requires`, and the frontend's `Assume`s;
- `Confirm/Sigs.lean`, which says what a declared type like `Drop(A, [i])` means for the arrays at a call, and what Python's
  own operations do;
- the printing for Z3 in `Main.lean`, and Z3's `unsat`. Most obligations are proved in Lean, by a normaliser for polynomials that's
  itself proved right (`Discharge.lean`). Z3 is asked the rest in a new process, with a reset before each;
- Lean's compiler, since `confirm` runs as native code;
- what `soundness` assumes of the stubs.

The hints, `Confirm/Guess.lean` and the OCaml code aren't trusted. A type annotation on a local (`h: Float[Tensor, "b d"] = ...`) isn't checked here: a
yes is about the arguments and what's returned.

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
| `Flow.lean` | `flow`, which walks a body with hints and collects obligations, and that a body it accepts is typed if they're valid |
| `Discharge.lean` | Proving obligations by normalising polynomials; `confirm`, `confirm_sound` and `confirmed` |
| `Examples.lean` | Primitives proved to conform; two programs proved well-typed; two wrong signatures that the checker once accepted, and that no solver can justify |
| `../Confirm/` | Reading and translating programs, and guessing: nothing here is proved |

## What it assumes

These are hypotheses of the theorem, not axioms:

- **The solver** (`Oracle.sound`): what it proves from some facts is true wherever they are.
- **The stubs** (`Conforms`): a library function accepts whatever its signature does, and returns what it says.

The theorem is about the calculus. It isn't about the OCaml code, Z3, the Python frontend, or the shipped stubs. `confirm` takes
the OCaml code out of that list, for the programs that it says yes to.
