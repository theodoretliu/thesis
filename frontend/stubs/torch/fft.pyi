"""Shape signatures for torch.fft, without n and s, which change the sizes."""

from typing import Literal, overload

from jaxtyping import Shaped
from torch import Tensor

def fft(input: Shaped[Tensor, "*A"], *, dim: int = -1, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*setat(A,dim,A[dim])"]:
    assert A[dim] >= 1
def ifft(input: Shaped[Tensor, "*A"], *, dim: int = -1, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*setat(A,dim,A[dim])"]:
    assert A[dim] >= 1
def rfft(input: Shaped[Tensor, "*A"], *, dim: int = -1, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*setat(A,dim,A[dim]//2+1)"]:
    assert A[dim] >= 1
def irfft(input: Shaped[Tensor, "*A"], *, dim: int = -1, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*setat(A,dim,2*(A[dim]-1))"]:
    assert A[dim] >= 2
def fft2(input: Shaped[Tensor, "*A h w"], *, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*A h w"]:
    assert h >= 1 and w >= 1
def ifft2(input: Shaped[Tensor, "*A h w"], *, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*A h w"]:
    assert h >= 1 and w >= 1
def rfft2(input: Shaped[Tensor, "*A h w"], *, norm: Literal["forward", "backward", "ortho"] = "backward") -> Shaped[Tensor, "*A h w//2+1"]:
    assert h >= 1 and w >= 1
def fftshift(input: Shaped[Tensor, "*A"], dim: int) -> Shaped[Tensor, "*A"]:
    assert -rank(A) <= dim and dim < rank(A)
def ifftshift(input: Shaped[Tensor, "*A"], dim: int) -> Shaped[Tensor, "*A"]:
    assert -rank(A) <= dim and dim < rank(A)
def fftfreq(n: int, d: float = 1.0) -> Shaped[Tensor, "n"]:
    assert n >= 1
def rfftfreq(n: int, d: float = 1.0) -> Shaped[Tensor, "n//2+1"]:
    assert n >= 1
