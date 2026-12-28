# An executable model of the shape calculus

The calculus of [`writeup/theory.tex`](../../writeup/theory.tex), as a program, to test the rules and to compare
them with the real checker. It needs only Python 3.9.

| File | What it has |
|---|---|
| `calculus.py` | The small-step machine and the static rules, on a fragment of the checker's IR. Lists of arrays can be run but not typed. The solver is replaced by trying every valuation in a small box |
| `library.py` | 26 primitives: a signature, and what each does to shapes |
| `fuzz.py` | Random programs, given to the model and the checker, and run |
| `mutants.py` | Breaks one rule of the checker at a time, and counts the programs until `fuzz.py` notices |
| `errata.py` | The rules of the 2020 thesis exactly as printed, and a counterexample for each erratum |

```sh
python3 spec/model/errata.py
python3 spec/model/fuzz.py --programs 10000 --seed 1   # build the checker first
python3 spec/model/mutants.py                          # needs dune; takes a while
```

Both take `--confirm PATH`, for the checker that's proved right in [`proofs/`](../../proofs/README.md): what the real one
accepts then counts as a mistake only if `confirm` says yes to its derivation.

`fuzz.py` exits with 1, and prints the program and arguments, if the model or the checker accepts something that goes
wrong. A program that both accept says little: most of the power is in the *near misses*, declared types that fit
some of a program's runs and not others, so that accepting one is always a bug. After changing the generator, run
`mutants.py`: a clean result only means something if the mutants are caught.
