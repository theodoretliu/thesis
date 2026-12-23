# Python's builtins on ints. Others, like len of a list, need more than shapes.

from typing import overload

from shapecheck.stubs import Dim

@overload
def min(a: int, b: int) -> Dim["min(a,b)"]: ...
@overload
def min(a: float, b: float) -> float: ...

@overload
def max(a: int, b: int) -> Dim["max(a,b)"]: ...
@overload
def max(a: float, b: float) -> float: ...
