# CLAUDE.md

## Building the checker

The OCaml shape checker lives in `checker/` and builds with the local opam
switch at `checker/_opam` (dune 3.24). Run dune from `checker/`:

```sh
dune build
dune test --force
dune fmt
```

A SessionStart hook in `.claude/settings.json` writes
`opam env --switch=checker --set-switch` into the session environment, so plain
`dune` resolves to the local switch. Without it, `dune` falls through to the
global default switch (`coq818`, dune 3.22), which fails with "Version 3.24 of
the dune language is not supported".

If you see that error, the hook didn't apply (e.g. the local switch doesn't
exist yet). Either create the switch per `checker/README.md`, or prefix
commands explicitly:

```sh
opam exec --switch=. -- dune build
```

## The Python frontend

`frontend/` is the jaxtyping frontend (Python 3.9+, stdlib only; see
`frontend/README.md`). It shells out to the checker CLI at
`checker/_build/default/bin/shapecheck.exe`, so build the checker first. From
`frontend/`:

```sh
python -m shapecheck ../examples/pass/*.py
python -m unittest discover -s tests -t .
uvx ruff format . && uvx ruff check .
```

`examples/pass/*.py` must check, and each `examples/fail/*.py` must fail with
every `# expect-error:` substring in its output.

`examples/goal/transformer.py` is the first goal (docs/12-transformer-goal.md),
`examples/goal/gpt.py` (nanoGPT) the second (docs/17-nanogpt-goal.md),
`examples/goal/llama.py` (Llama 3) the third (docs/23-llama-goal.md),
`examples/goal/mamba.py` (Mamba) the fourth (docs/30-mamba-goal.md),
`examples/goal/resnet.py` (ResNet) the fifth (docs/34-resnet-goal.md),
`examples/goal/unet.py` (a diffusion U-Net) the sixth (docs/41-unet-goal.md),
`examples/goal/swin.py` (Swin Transformer) the seventh (docs/44-swin-goal.md), and
`examples/goal/sam.py` (Segment Anything's image encoder) the eighth (docs/48-sam-goal.md).
All eight check.
`frontend/tests/test_goal.py`, `test_gpt_goal.py`, `test_llama_goal.py`,
`test_mamba_goal.py`, `test_resnet_goal.py`, `test_unet_goal.py`,
`test_swin_goal.py` and `test_sam_goal.py` ratchet which of their functions check: when one starts checking, add it to `PASSING`.

## The proofs

`proofs/` proves the calculus sound in Lean, and builds `confirm`, which checks
the checker's answers again (docs/38-derivations.md). `scripts/test.sh` builds
it and confirms the examples. It needs `scripts/get-lean.sh` to have been run
once in this clone. After changing `typing.ml`'s rules, or what the frontend
sends, expect to change `proofs/Confirm/` too. `UNCONFIRMED` in
`proofs/examples.py` lists what isn't confirmed, and why.

## Stopping processes

Other sessions, and the user's own programs, run on this machine. Only stop
processes that you started, by PID:

- Note the PID when you start one (`cmd & pid=$!`), or use the harness's own
  background tasks, and then `kill "$pid"`. Better, start it with `timeout`.
- Don't use `pkill` or `killall`, not even for `shapecheck.exe`: other sessions
  run the checker too.
- If you've lost the PID, list the candidates with `ps -axo pid,ppid,etime,command`,
  check that each one is yours, and `kill` those PIDs.

This has gone wrong: `pkill -f "shapecheck.exe" -u $USER -P 1` probably killed
the user's other Claude Code sessions. macOS's `pkill` and `pgrep` stop reading
options at the first pattern, so `-u`, the user name, `-P` and `1` were patterns
too, and with `-f` they match nearly every command line. `2>/dev/null` hid any
errors.

## Landing on main

Several sessions and agents work on this repository at once, and all land on
`main` without PRs. So:

- Work on a branch, and in a worktree of your own (`git worktree add`) if
  another session is using this checkout. Don't commit on `main`, and don't
  switch branches or touch files in another session's worktree.
- Stage files by name, never with `git add -A` or `git add .`: that once
  committed another agent's worktree.
- Land with `scripts/land.sh "Title" "Body"`, and no other way. It takes a
  lock, merges `origin/main`, runs every check on the result, and pushes one
  commit. If it reports a conflict or a failed check, nothing landed: fix it
  on your branch and run it again. Never force-push.
- The primary checkout stays on `main`, and landing fast-forwards it.
- Land at semantic checkpoints: a feature with its tests and docs, not a
  snapshot of work in progress.
- The next free number in `docs/` is taken by whoever lands first. Renumber
  yours if `main` has it already.
