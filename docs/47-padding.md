# Padding to a multiple

**Gap:** a size that's padded so that something divides it, which most models that take inputs of any size do.

```python
pad = (n - t % n) % n
if pad > 0:
    x = F.pad(x, (0, 0, 0, pad))
return x.view(b, (t + pad) // n, n, d)      # [b, ceil(t / n), n, d]
```

It was accepted in some forms, needed `t % n == 0` for no reason in others, and was rejected when written `-t % n`. The solver can't tell that
such quotients are equal when `n` isn't a number. It was the most common reason that our tests of the checker on harder tasks failed for a correct
program.

## Decisions

- **Quotients are written in one way.** `(n * k + a) // n` was already `k + a // n`. Now a quotient whose dividend starts with a
  minus is turned around: `-a // n` is `-1 - (a - 1) // n`, for any `a` and a positive `n`. Then every way to pad `t` gives
  `n * (1 + (t - 1) // n)`. (`floor_div` in `typing.ml`.)
- **A sum can be a product.** `n + n * k` has the factors `n` and `1 + k`, so a `view` of it by `n` cancels.
- **Branches that agree give one size.** `t + pad` if `pad > 0`, and otherwise `t`, is `t + pad` if `pad` can't be negative. What a branch
  computes is only defined where it ran, so its size is written out before the two are compared.
- **An int is true unless it's 0.** `if pad:` said nothing about `pad`. In the IR, `Truth` replaces `Unknown`.
- **A statement may need several relations.** `rows[:h, None] + cols[None, :w]` needs `h <= side` and `w <= side`, but the second is only
  noticed once the first is assumed. It's tried again for as long as there are new ones.
- **Lean isn't told how to rewrite.** It proves one fact: if `n * q <= a < n * q + n`, then `a // n = q`, for any `q`. Which `q` to try is a guess, made
  with the same rules, and Z3 only has to show that the bounds hold. It also cancels the factors that both sides of an equation have.

## Results

- 4 more solutions to the harder tasks are accepted, 46 of 96 in all: two for G6 and two for S4.
- Lean confirms every function in `examples/pass/padding.py`.
- `test_gaps.ml` rewrites random quotients and evaluates them at random numbers. Its first run found an endless loop: Z3 writes a product either flat or nested, so a
  term's sign changed each time it was looked at. 4,000 have been compared, with none different.

## Limitations

- A return type has to say how the padded size depends on the original. If it's only called `p`, callers know nothing of it, and
  that's why T3 still fails.
- `n` has to be known to be positive, from an assert or a requirement that's inferred.
- `(pad := -t % n)` isn't supported: assign it first.
