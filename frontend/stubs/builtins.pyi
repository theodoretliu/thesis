# Python's builtins on ints, shapes and arrays.

from typing import overload

from jaxtyping import Shaped
from shapecheck.stubs import Dim, Shape
from torch import Tensor

# a float is like a 0-d array. an int parameter accepts one too, so for min and
# max those come first

@overload
def min(a: Shaped[Tensor, "*A"], b: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def min(a: Shaped[Tensor, "*A"], b: int) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def min(a: int, b: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def min(a: int, b: int) -> Dim["min(a,b)"]: ...
@overload
def min(a: float, b: float) -> float: ...

@overload
def max(a: Shaped[Tensor, "*A"], b: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def max(a: Shaped[Tensor, "*A"], b: int) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def max(a: int, b: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]:
    assert rank(A) == 0
@overload
def max(a: int, b: int) -> Dim["max(a,b)"]: ...
@overload
def max(a: float, b: float) -> float: ...

@overload
def len(x: Shape["*A"]) -> Dim["rank(A)"]: ...
@overload
def len(x: Shaped[Tensor, "n *A"]) -> Dim["n"]: ...

# int(a / b), math.floor(a / b) and math.ceil(a / b), which the frontend calls
# with a and b, since a quotient of ints is exact only if it's never a float.
# For floats the result is some int

@overload
def int_quotient(a: int, b: int) -> Dim["a//b"]:
    assert a >= 0 and b > 0
@overload
def int_quotient(a: int, b: int) -> int: ...
@overload
def int_quotient(a: float, b: float) -> float: ...

@overload
def floor_quotient(a: int, b: int) -> Dim["a//b"]:
    assert b > 0
@overload
def floor_quotient(a: int, b: int) -> int: ...
@overload
def floor_quotient(a: float, b: float) -> float: ...

@overload
def ceil_quotient(a: int, b: int) -> Dim["0-(0-a)//b"]:
    assert b > 0
@overload
def ceil_quotient(a: int, b: int) -> int: ...
@overload
def ceil_quotient(a: float, b: float) -> float: ...

# whether an array's entries are true: iterating over a matrix gives rows,
# which aren't true or false. a bool is a float here
def all(x: Shaped[Tensor, "n"]) -> float: ...
def any(x: Shaped[Tensor, "n"]) -> float: ...

# torch.stack(xs, dim) and torch.cat(xs, dim), where xs is a list that the
# function made: the frontend passes its n arrays, which all have shape *A, as
# one array. torch rejects an empty list
def list_stack(tensors: Shaped[Tensor, "n *A"], dim: int = 0) -> Shaped[Tensor, "*insertat(A,dim,n)"]:
    assert n >= 1
def list_cat(tensors: Shaped[Tensor, "n *A"], dim: int = 0) -> Shaped[Tensor, "*setat(A,dim,n*A[dim])"]:
    assert n >= 1

# ---- torch.utils.data (see Translator.dataset): the arrays of a TensorDataset ----

def data_with(first: Shaped[Tensor, "n *A"], x: Shaped[Tensor, "m *B"]) -> Shaped[Tensor, "m *B"]:
    assert n == m
def data_size(batch_size: int) -> Dim["batch_size"]:
    assert batch_size >= 1
# the last batch may be smaller
@overload
def data_batch(x: Shaped[Tensor, "n *A"], size: int) -> Shaped[Tensor, "size *A"]:
    assert size >= 1 and n == size * (n // size)
@overload
def data_batch(x: Shaped[Tensor, "n *A"], size: int) -> Shaped[Tensor, "k *A"]:
    assert size >= 1
    assert 1 <= k and k <= size and k <= n
# the one at an index, in a loop that counts them: only the last can be smaller
@overload
def data_batch_at(x: Shaped[Tensor, "n *A"], size: int, i: int) -> Shaped[Tensor, "size *A"]:
    assert size >= 1 and n == size * (n // size)
@overload
def data_batch_at(x: Shaped[Tensor, "n *A"], size: int, i: int) -> Shaped[Tensor, "k *A"]:
    assert size >= 1
    assert 1 <= k and k <= size and k <= n and k == min(size, n - i * size)
def data_full_batch(x: Shaped[Tensor, "n *A"], size: int) -> Shaped[Tensor, "size *A"]:
    assert size >= 1
def data_like(first: Shaped[Tensor, "k *A"], x: Shaped[Tensor, "n *B"]) -> Shaped[Tensor, "k *B"]: ...
def data_batches(x: Shaped[Tensor, "n *A"], size: int) -> Dim["(n + size - 1) // size"]:
    assert size >= 1
def data_full_batches(x: Shaped[Tensor, "n *A"], size: int) -> Dim["n // size"]:
    assert size >= 1
# how many ints a range gives. start and stop change places if it goes down
def range_count(start: int, stop: int, step: int) -> Dim["(stop - start + step - 1) // step"]:
    assert step >= 1
def range_rows(start: int, stop: int, step: int) -> Dim["min(stop-start,step)"]: ...
# lists of what's made of each batch (see gather.py)
@overload
def gathered(x: Shaped[Tensor, "k *R"], rows: int) -> Shaped[Tensor, "1 *R"]:
    assert k == rows
@overload
def gathered(x: Shaped[Tensor, "1 *R"], rows: int) -> Shaped[Tensor, "2 *R"]: ...
@overload
def gathered(x: Shaped[Tensor, "k *R"], rows: int) -> Shaped[Tensor, "3 *R"]: ...
@overload
def gathered_all(tensors: Shaped[Tensor, "m 1 *R"], rows: int) -> Shaped[Tensor, "rows *R"]:
    assert m >= 1 and rows >= 0
@overload
def gathered_all(tensors: Shaped[Tensor, "m 2 *R"], rows: int) -> Shaped[Tensor, "m *R"]:
    assert m >= 1
@overload
def gathered_all(tensors: Shaped[Tensor, "m k *R"], rows: int) -> Shaped[Tensor, "total *R"]:
    assert m >= 1
@overload
def gathered_some(tensors: Shaped[Tensor, "m 2 *R"]) -> Shaped[Tensor, "m *R"]:
    assert m >= 1
@overload
def gathered_some(tensors: Shaped[Tensor, "m k *R"]) -> Shaped[Tensor, "total *R"]:
    assert m >= 1
def loop_last(start: int, stop: int) -> Dim["stop - 1"]:
    assert start < stop
# the length is how many iterations run before the last one, if there's a `break`
def loop_end(start: int, stop: int) -> Shaped[Tensor, "before"]:
    assert start < stop
    assert start + before < stop
def data_lengths(x: Shaped[Tensor, "n *A"], sum_of_lengths: int) -> None:
    assert sum_of_lengths == n
@overload
def data_part(x: Shaped[Tensor, "n *A"], length: int) -> Shaped[Tensor, "length *A"]:
    assert length >= 0
@overload
def data_part(x: Shaped[Tensor, "n *A"], length: int) -> Shaped[Tensor, "k *A"]: ...
def data_some(x: Shaped[Tensor, "n *A"]) -> Shaped[Tensor, "k *A"]: ...
# a dataset class's items: how many there are may not be known
def data_items(x: Shaped[Tensor, "*A"], n: int) -> Shaped[Tensor, "max(n,0) *A"]: ...
def data_unknown(x: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "n *A"]: ...

# a range with a float in it, whose length depends on how it's rounded
def arange_floats(start: float, end: float, step: float) -> Shaped[Tensor, "n"]: ...
# a target of floats has the probability of each class
@overload
def cross_entropy_floats(input: Shaped[Tensor, "c"], target: Shaped[Tensor, "c"]) -> Shaped[Tensor, ""]:
    assert c >= 1
@overload
def cross_entropy_floats(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n c *D"]) -> Shaped[Tensor, ""]:
    assert c >= 1
def cross_entropy_each(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n c *D"]) -> Shaped[Tensor, "n *D"]:
    assert c >= 1

# x[mask], given the positions where the mask is true (see masks.py)
def mask_places(mask: Shaped[Tensor, "*A"]) -> Int[Tensor, "how_many"]:
    assert how_many <= prod(A)
def masked_rows(mask: Shaped[Tensor, "*A"], x: Shaped[Tensor, "*A *R"], places: Int[Tensor, "how_many"]) -> Shaped[Tensor, "how_many *R"]: ...
def masked_second(mask: Shaped[Tensor, "*A"], x: Shaped[Tensor, "n *A *R"], places: Int[Tensor, "how_many"]) -> Shaped[Tensor, "n how_many *R"]: ...
def masked_last(mask: Shaped[Tensor, "*A"], x: Shaped[Tensor, "*R *A"], places: Int[Tensor, "how_many"]) -> Shaped[Tensor, "*R how_many"]: ...

# F.pad(x, (l, r)), where a negative one crops
@overload
def pad_or_crop(input: Shaped[Tensor, "*A n"], l: int, r: int) -> Shaped[Tensor, "*A n+l+r"]:
    assert 0 - min(l, 0) - min(r, 0) <= n
@overload
def pad_or_crop(input: Shaped[Tensor, "*A m n"], l: int, r: int, t: int, b: int) -> Shaped[Tensor, "*A m+t+b n+l+r"]:
    assert 0 - min(l, 0) - min(r, 0) <= n and 0 - min(t, 0) - min(b, 0) <= m
@overload
def pad_or_crop(input: Shaped[Tensor, "*A k m n"], l: int, r: int, t: int, b: int, f: int, e: int) -> Shaped[Tensor, "*A k+f+e m+t+b n+l+r"]:
    assert 0 - min(l, 0) - min(r, 0) <= n and 0 - min(t, 0) - min(b, 0) <= m
    assert 0 - min(f, 0) - min(e, 0) <= k
