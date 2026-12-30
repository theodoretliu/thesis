# Confirming the checker's answers in Lean

**Gap:** the theorem in [`proofs/`](../proofs/README.md) is about a calculus. That the OCaml checker only accepts what the
calculus types was an argument on paper, and hole 8 (91d2b5e) had already shown one of those arguments to be wrong.

Now `shapecheck.exe --derivation` prints the choices that it made, and `confirm`, a program in Lean, checks the body again:

```
program.json (from the frontend) ──┬── shapecheck --derivation ── hints ──┐
                                   └──────────────────────────────── confirm ── yes / no / not covered
```

`confirm` generates the obligations itself, from the program that the frontend sent. The theorem `confirm_sound` says that if
it accepts a body and its obligations are valid, then the body has a typing derivation, whatever the hints were. `confirmed` puts that together with
`soundness`. So what the OCaml code believes doesn't matter: a wrong rule there can make `confirm` say no, and can't make it say yes.

## Decisions

- **Hints, not proof terms.** The derivation has which overload, which branches are dead, whether to split after an `if`,
  and how each array grows in an iteration. Substitutions, joins, invariants and the types of the ways out are worked out again in Lean,
  by code that isn't proved and doesn't have to be, since `flow` checks what it finds. This keeps the OCaml changes small: notes in
  `typing.ml` that do nothing without the flag, `derivation.ml`, and its printer.
- **One derivation for all of a program.** Each function has one signature with its own inferred `requires`, and callers are held to
  the same one.
- **Z3 is asked less, and separately.** Obligations are normalised as polynomials, by a function proved right, and most are done there. The rest are
  listed with their facts, and asked of a new Z3 process. One that Z3 gives up on is asked again with fewer facts, and a
  product by its factors ([docs/44](44-swin-goal.md)).
- **A rule was added.** `cases` lets a command be checked once where a fact holds and once where it doesn't, for the first
  iteration of a loop that's checked by itself. Its case of the soundness proof splits on φ.

## Results

| | Functions | Yes | No | Not covered | Obligations | Left to Z3 |
|---|---|---|---|---|---|---|
| `examples/pass` | 168 | 163 | 1 | 4 | 1,185 | 278 |
| The five goal models | 126 | 122 | 0 | 4 | 2,939 | 819 |
| Random programs that the checker accepts | 65,879 | 65,460 | 398 | 21 | 774,078 | 49,749 |

A function that's checked once for each case, like a flag's values, is counted once for each.

What isn't confirmed, of the examples:

- A signature of its own with a `*#b` parameter (`attention`, `masked_softmax`): it stands for many signatures, one for each way to broadcast.
- A comprehension over a shape, `[d if i == 1 else 1 for i, d in enumerate(x.shape)]` (`scale_last`, `reshape_for_broadcast`).
- Two constructors where a size is an int that isn't modelled, `int(scale * hidden)`, and is only assumed to be a size.
- `lists.windows`, whose list starts empty: the width of its items isn't found, so the first guess at them is wrong. (Confirmed since [docs/53](53-training-steps.md).)

The random programs are 80,000 of `spec/model/fuzz.py`'s. What the checker accepts of them was also run, without a shape error. For at least
257 of the 398, the step that fails is that some code can't run: a hint can say so too early, before the assert that makes it so.

## Does it notice?

`spec/model/mutants.py --confirm` breaks a rule of the OCaml checker, has it check random programs, and gives its
derivations to `confirm`. Each of these was accepted by the broken checker and does go wrong when run:

| Broken rule | Wrongly accepted | Confirmed |
|---|---|---|
| for: no check of the value before the loop | 18 | 0 |
| for: nor of the one before a peeled loop | 1 | 0 |
| for: a continue in a peeled first iteration | 61 | 0 |
| loop: the way out without a break | 7 | 0 |
| an int that isn't known is a size | 1 | 0 |
| and, or: every operand's facts are kept | 136 | 0 |
| for: a break changes nothing | 130 | 0 |
| for: a guessed size is natural | 9 | 0 |
| for: a peeled loop always runs | 55 | 0 |
| for: the normal end exists in spite of a break | 3 | 0 |
| for: the invariant isn't checked | 250 | 0 |
| if: the else branch isn't joined | 27 | 0 |
| a call's requires isn't checked | 46 | 0 |
| the solver proves everything | 41,664 | 0 |

The last isn't a rule: it makes every proof succeed, so that the checker accepts nearly anything whose ranks fit.
`examples/fail` says the same: with derivations forged to say that they're fine, none of the 40 functions that the
checker rejects is confirmed. That's weaker, since for about half of them the checker had stopped before giving a hint that's needed.

## What's still trusted

Reading the program, its translation to the calculus, what declared types and Python's operations mean, printing for Z3, and Z3's `unsat`.
[`proofs/README.md`](../proofs/README.md#whats-trusted) has the list. The frontend and the stubs are as before.
A type annotation on a local isn't checked by `confirm`, so a yes doesn't cover it.

`python3 proofs/examples.py` reruns the first two rows, and fails if anything else stops being confirmed. `scripts/test.sh`
builds the proofs and runs it, so every landing does. That needs Lean, which `scripts/get-lean.sh` puts in `proofs/_lean`.
