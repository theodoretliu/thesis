# Does the checker help an agent change a model?

**Short answer:** not on these edits. A small model made all of them correctly without it. What it did show is that a
smoke run misses about one breaking bug in seven, and that the checker catches most of those, in code that it can read.
For new code, it often can't.

Everything is in `experiments/agents`.

## The agents

24 edits to the five goal models. Six ask for one change (dilate the convolution, make the head size a setting). 18 ask for
two or three that interact (grouped queries with memory slots that no mask hides, a sliding window that holds through the
cache). That's about 45 changes in all. Each edit has a smoke run at one ordinary config, under jaxtyping's runtime checker,
and hidden tests at other configs: odd image sizes, sequences shorter than the window, batch size 1, every option off. A
solution of ours passes every hidden test, and the unedited model fails.

Each edit was made three times by Claude Haiku 5.5, with different tools. The instructions were otherwise the same.

| | passed | tokens (18 harder edits) | time (sum over agents) |
|---|---|---|---|
| the smoke run only | 24 of 24 | 402k | 9.5 min |
| the smoke run and the checker | 24 of 24 | 467k | 13.6 min |
| the smoke run and any Python | 24 of 24 | 418k | 11.0 min |

So there was nothing for the checker to improve, and it cost time and tokens. It did prompt one agent to assert that a
prefix is shorter than the block, which the edit had left unsaid. The agent with Python found that too.

This is one run of each, with 4 agents per arm, on models that every language model has seen many times. It says that
shape errors aren't what goes wrong when a current model makes an edit of this size. It doesn't say what happens over long
sessions, in unfamiliar code, or with a weaker model.

Two agents each used a tool that they were told not to (a `python3` script to make an edit or to patch their own test).
Another tried to and was blocked. By the paths in their commands, none read a solution or another arm's work.

## The bugs

Agents that make no mistakes can't show what a tool would catch. So `bugs.py` makes the mistakes: 360 random one-place
changes to the nine solutions that the checker accepts, such as one size for another, an axis off by one, or a dropped
transpose.

| | |
|---|---|
| break some config | 278 |
| of those, the smoke run misses | 40 |
| of those 40, the checker rejects | 31 |

The 9 that both miss:

- 3 give wrong numbers with the right shapes, like a softmax over the wrong axis.
- 2 make an assert in a constructor fail. The checker takes such an assert as given and doesn't ask whether the settings
  meet it.
- 2 make the table of positions the wrong size, and it still runs.
- 1 indexes past the end of an embedding. The range of an index isn't part of a shape.
- 1 makes the model need `block_size` to divide `n_embd`. The checker infers that and says so in a note, but nothing in the
  file calls the model with sizes that break it, so it isn't an error.

82 changes broke no hidden test, and the checker rejected 26 of those. By reading them (not by running them), most look
like real mistakes that the tests don't reach. Many are in the attention path for when flash attention is missing, or in
`generate`. Others need a config that no test has, such as an odd `d_model` after its assert was weakened. A few would run
and only compute the wrong thing, like scaling by the batch size, and one drops a `contiguous()` that this version of
PyTorch turned out not to need there.

The bugs are random, and not the ones that people or agents make. They're also only in code that the checker can read.

## What it can't read

That's the real limit. Of our 24 solutions, all right, the checker accepted 4. After about 80 stubs were added, with the
six single edits in view, it accepts 9: 5 of those six, and 4 of the 18 harder ones, which had no part in choosing the
stubs. The agents' own solutions to those 18 fared no better: it accepts 1, 3 and 1 of them in the three arms. All the
others are right too, by the tests, and get an error.

So an agent has to tell a gap from a bug. These did, but it also changed their code: one removed two annotations that the
checker couldn't read, and in the pilot one split a call into two branches for it.

What stops it, roughly from the most common:

- a module that's made or not, by a setting: `self.up = nn.Linear(a, b) if a else None`, `if fpn != 0: self.lateral = ...`
- an annotation or a size that depends on an optional setting: `{self.head_dim//2}` where `head_dim` may be None
- a list of arrays from a loop over modules: `torch.stack([p(x) for p in self.heads], dim=2)`
- indexing with an array: `self.rel[:, r]`
- `mean` over two dims, `new_zeros`, `scatter`, `unfold`

## What follows

- The checker is worth running where tests don't reach: unusual configs, and paths that no test takes.
- Reading more code matters more than proving more about it. The list above is the next work, in that order.
- The next experiment should find edits that agents get wrong before it asks what helps.

## Running it

```sh
cd experiments/agents
export EXP_PYTHON=...   # a Python with torch, numpy, einops, jaxtyping and beartype
python3 harness.py validate              # our solutions pass, and the unedited models don't
python3 harness.py setup checker DIR     # workspaces for an arm: smoke, checker or python
python3 harness.py grade DIR
python3 bugs.py 40 1 T1 G1 L1 S1 R1 T5 G6 L2 L4 > bugs.jsonl
python3 bug_summary.py results/bugs.jsonl
```
