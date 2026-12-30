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
