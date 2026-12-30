# Code at the top level of a file

**Gap:** only functions with annotations were checked. A script makes its model and trains it at the top level of the file, and that was ignored: this was `ok`.

```python
net = Net(64, 10)
x = torch.randn(32, 65)
loss = F.cross_entropy(net(x), y)
```

```
in the top level, `loss = F.cross_entropy(net(x), y)`: Net.forward: Could not type check: parameter x (array[n, d], given array of shape [32, 65]): expected d = 64, got 65
```

## How

The top level is checked like the body of a function that nothing calls (`frontend/shapecheck/toplevel.py`). `if __name__ == "__main__":` is taken to hold.

**What isn't supported is skipped, and not an error,** since much of a script isn't about shapes. A note gives the lines, and why:

```
script.py:14: note: lines 14-16, 73-74 not checked: no stub for `argparse.ArgumentParser` (line 14); ...
script.py: ok (5 functions and the top level checked)
```

- What a skipped statement assigns isn't known after it, so what uses that is skipped too.
- Neither is what it may change: a module or a config that it's given, every module if it sets an attribute, and everything after `exec`.
- If it may leave a loop early, the whole loop is skipped.
- Some things are errors even so: arguments that a function in the file doesn't take, and a name that's used before anything defines it.

After an error, the rest is checked without that statement, so a script can have several errors. A function still only gives its first.

**Constants.** `n_embd = 64` at the top level is read as 64 in the functions that use it, if it's only assigned once. It may be a number, a string, or arithmetic on others.

**Reused names.** A loop had to keep the shape of each name that it assigns. Now it needn't if each iteration assigns the name before reading it, and nothing reads it later. That goes for functions too.

`exit()` and `sys.exit()` end a path, like `raise`.

## Results

- Of 1,000 random changes to `examples/pass/script.py`, 745 fail in PyTorch, and 616 of those are errors here. None of the other 129 is a wrong shape: they're values, dtypes, and mistakes on
  lines that are skipped (a few undefined names are found since). Of the 255 that run, 53 are errors here, and the first error of each is in a function, whose annotations or requirements it breaks.
- About 3,000 files of PyTorch, NumPy, einops and this repository were checked for errors at their top level. The first runs gave eight files with false alarms and two crashes, which are fixed, and there are none now.
- Lean confirms the top level of `examples/pass/script.py`, like any function.

## Limitations

- A skipped statement hides what's wrong with it, whatever it is. That includes most mistakes that aren't about shapes, like `optimizer.zero_grads()` or adding a number to a module.
- What's read from a file isn't known. (Nor was what comes from `argparse` or a `DataLoader`, until [docs/55](55-arguments-and-loaders.md).)
- A function can't use the top level's arrays or modules, only its numbers and strings.
- If any function in the file has a `global` statement, the top level isn't checked.
- `while` and `try` are skipped.
