# Python's builtins on ints, shapes and arrays.

from typing import overload

from jaxtyping import Shaped
from shapecheck.stubs import Dim, Shape
from torch import Tensor

@overload
def min(a: int, b: int) -> Dim["min(a,b)"]: ...
@overload
def min(a: float, b: float) -> float: ...

@overload
def max(a: int, b: int) -> Dim["max(a,b)"]: ...
@overload
def max(a: float, b: float) -> float: ...

@overload
def len(x: Shape["*A"]) -> Dim["rank(A)"]: ...
@overload
def len(x: Shaped[Tensor, "n *A"]) -> Dim["n"]: ...
