"""Run unet.py under jaxtyping's runtime checker, to show the goal is correct
code: DDPM's network for CIFAR-10, Stable Diffusion's autoencoder, and small
networks with other structures, on images of a few sizes.

    uvx --python 3.12 --with torch --with jaxtyping --with beartype \\
        python examples/goal/run_unet.py
"""

import sys
from pathlib import Path

import torch
from jaxtyping import install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("unet", "beartype.beartype"):
    import unet as U


@torch.no_grad()
def denoise(model: U.Model, sizes, channels: int = 3):
    model.eval()
    for b, h, w in sizes:
        x = torch.rand(b, model.in_channels, h, w)
        t = torch.randint(0, 1000, (b,)) if model.use_timestep else None
        assert model(x, t).shape == (b, channels, h, w)


denoise(U.ddpm_cifar10(), [(2, 32, 32), (1, 16, 40)])
print("ddpm_cifar10: ok")

with torch.no_grad():
    encoder, decoder = U.kl_f8_encoder().eval(), U.kl_f8_decoder().eval()
    moments = encoder(torch.rand(1, 3, 64, 48))
    assert moments.shape == (1, 8, 8, 6)
    assert decoder(moments[:, :4]).shape == (1, 3, 64, 48)
    # the sizes round down
    assert encoder(torch.rand(1, 3, 39, 33)).shape == (1, 8, 4, 4)
print("kl_f8: ok")

for mult, blocks, attention, conv, timestep in [
    ((1,), 1, (), True, True),
    ((1, 2, 3), 1, (8, 4), False, True),
    ((2, 1), 3, (16,), True, False),
]:
    kw = dict(ch=32, ch_mult=mult, num_res_blocks=blocks, attn_resolutions=attention)
    kw.update(resamp_with_conv=conv, in_channels=5, resolution=16)
    denoise(U.Model(out_ch=7, use_timestep=timestep, **kw), [(2, 16, 16), (1, 4, 8)], 7)
    with torch.no_grad():
        f = 2 ** (len(mult) - 1)
        z = U.Encoder(out_ch=7, z_channels=6, double_z=False, **kw)(torch.rand(2, 5, 16, 24))
        assert z.shape == (2, 6, 16 // f, 24 // f)
        assert U.Decoder(out_ch=7, z_channels=6, tanh_out=True, **kw)(z).shape == (2, 7, 16, 24)
print("other structures: ok")

for name, bad in [
    ("an odd size", lambda: denoise(U.ddpm_cifar10(), [(1, 36, 36)])),
    ("33 channels", lambda: U.AttnBlock(33)),
]:
    try:
        bad()
    except Exception as e:
        print(f"{name} fails: {type(e).__name__}")
    else:
        raise AssertionError(name)
