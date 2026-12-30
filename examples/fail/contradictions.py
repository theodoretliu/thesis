from jaxtyping import Float
from torch import Tensor


# both can't hold, so what follows was never checked
# expect-error: in halves, `assert n % 4 == 2`: this assert always fails
def halves(x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
    b, n = x.shape
    assert n % 4 == 0
    assert n % 4 == 2
    return x.view(7)


# expect-error: in crop, `assert t > x.size(1)`: this assert always fails, given that the function
# expect-error: t <= n
def crop(x: Float[Tensor, "b n"], y: Float[Tensor, "b t"], t: int) -> Float[Tensor, "b t"]:
    y = x[:, :t] + y
    assert t > x.size(1)
    return y
