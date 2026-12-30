"""What a training loop uses besides arrays: optimizers, learning rate
schedulers and gradient scalers.

None of them is a shape, or changes one. So each is a kind of value, like
torch.device, and its calls are only checked for their arguments' names, and
for what's given as the parameters. The names are PyTorch 2.16's: ! marks one
that must be given, and * one that's keyword-only. tests/fuzz_stubs.py compares
them with the installed version."""

from __future__ import annotations

import ast

OPTIMIZER = "torch.optim.Optimizer"
SCHEDULER = "torch.optim.lr_scheduler.LRScheduler"
SCALER = "torch.amp.GradScaler"
PARAMETERS = "list of parameters"
STRING = "str"

CONSTRUCTORS = {
    f"torch.optim.{name}": (OPTIMIZER, spec.split())
    for name, spec in {
        "ASGD": "params! lr lambd alpha t0 weight_decay foreach maximize differentiable capturable",
        "Adadelta": "params! lr rho eps weight_decay foreach capturable* maximize* differentiable*",
        "Adafactor": "params! lr beta2_decay eps d weight_decay foreach* maximize*",
        "Adagrad": "params! lr lr_decay weight_decay initial_accumulator_value eps foreach "
        "maximize* differentiable* fused*",
        "Adam": "params! lr betas eps weight_decay amsgrad foreach* maximize* capturable* "
        "differentiable* fused* decoupled_weight_decay*",
        "AdamW": "params! lr betas eps weight_decay amsgrad maximize* foreach* capturable* "
        "differentiable* fused*",
        "Adamax": "params! lr betas eps weight_decay foreach maximize* differentiable* capturable*",
        "NAdam": "params! lr betas eps weight_decay momentum_decay decoupled_weight_decay "
        "foreach* maximize* capturable* differentiable*",
        "RAdam": "params! lr betas eps weight_decay decoupled_weight_decay foreach* maximize* "
        "capturable* differentiable*",
        "RMSprop": "params! lr alpha eps weight_decay momentum centered capturable foreach "
        "maximize differentiable",
        "Rprop": "params! lr etas step_sizes capturable* foreach* maximize* differentiable*",
        "SGD": "params! lr momentum dampening weight_decay nesterov maximize* foreach* "
        "differentiable* fused*",
    }.items()
}
CONSTRUCTORS.update({
    f"torch.optim.lr_scheduler.{name}": (SCHEDULER, spec.split())
    for name, spec in {
        "ConstantLR": "optimizer! factor total_iters last_epoch",
        "CosineAnnealingLR": "optimizer! T_max! eta_min last_epoch",
        "CosineAnnealingWarmRestarts": "optimizer! T_0! T_mult eta_min last_epoch",
        "ExponentialLR": "optimizer! gamma! last_epoch",
        "LambdaLR": "optimizer! lr_lambda! last_epoch",
        "LinearLR": "optimizer! start_factor end_factor total_iters last_epoch",
        "MultiStepLR": "optimizer! milestones! gamma last_epoch",
        "MultiplicativeLR": "optimizer! lr_lambda! last_epoch",
        "OneCycleLR": "optimizer! max_lr! total_steps epochs steps_per_epoch pct_start "
        "anneal_strategy cycle_momentum base_momentum max_momentum div_factor "
        "final_div_factor three_phase last_epoch",
        "PolynomialLR": "optimizer! total_iters power last_epoch",
        "ReduceLROnPlateau": "optimizer! mode factor patience threshold threshold_mode "
        "cooldown min_lr eps",
        "SequentialLR": "optimizer! schedulers! milestones! last_epoch",
        "StepLR": "optimizer! step_size! gamma last_epoch",
    }.items()
})  # fmt: skip
SCALE = "init_scale growth_factor backoff_factor growth_interval enabled"
CONSTRUCTORS["torch.amp.GradScaler"] = (SCALER, ["device", *SCALE.split()])
CONSTRUCTORS["torch.cuda.amp.GradScaler"] = (SCALER, SCALE.split())

CONSTRUCTORS["torch.device"] = ("torch.device", ["type!", "index"])

# the methods that are statements
METHODS = {
    OPTIMIZER: {"step": [], "zero_grad": ["set_to_none"]},
    # ReduceLROnPlateau's takes the loss, and the others' the epoch
    SCHEDULER: {"step": ["metrics"]},
    SCALER: {"step": ["optimizer!"], "unscale_": ["optimizer!"], "update": ["new_scale"]},
}

# what an annotation may call them, by the last part of its name
KINDS = {
    "str": STRING, "Optimizer": OPTIMIZER, "LRScheduler": SCHEDULER, "_LRScheduler": SCHEDULER,
    **{q.rpartition(".")[2]: kind for q, (kind, _) in CONSTRUCTORS.items()},
}  # fmt: skip

# these take the parameters first, and then what their stubs do
OVER_PARAMETERS = {"torch.nn.utils.clip_grad_norm_", "torch.nn.utils.clip_grad_value_"}


def arguments(names: list[str], e: ast.Call) -> tuple[dict[str, ast.expr], str]:
    """The arguments of a call by name, and what's wrong with them."""
    if any(isinstance(a, ast.Starred) for a in e.args) or any(k.arg is None for k in e.keywords):
        return {}, "`*` and `**` aren't supported here"
    positional = [n.rstrip("!") for n in names if not n.endswith("*")]
    if len(e.args) > len(positional):
        return {}, f"at most {len(positional)} positional arguments"
    out = dict(zip(positional, e.args))
    known = {n.rstrip("!*") for n in names}
    for k in e.keywords:
        if k.arg not in known:
            return {}, f"unexpected keyword argument `{k.arg}`"
        if k.arg in out:
            return {}, f"`{k.arg}` is given twice"
        out[k.arg] = k.value
    for n in names:
        if n.endswith("!") and n[:-1] not in out:
            return {}, f"missing `{n[:-1]}`"
    return out, ""


def group_loop(s: ast.For) -> tuple[ast.expr, list[ast.expr]] | None:
    """The optimizer and the new values, for a loop that sets options:

    for group in optimizer.param_groups:
        group["lr"] = lr"""
    over = s.iter
    if not (
        isinstance(over, ast.Attribute)
        and over.attr == "param_groups"
        and isinstance(s.target, ast.Name)
        and not s.orelse
    ):
        return None
    values = []
    for x in s.body:
        target = x.targets[0] if isinstance(x, ast.Assign) and len(x.targets) == 1 else None
        if not (
            isinstance(target, ast.Subscript)
            and isinstance(target.value, ast.Name)
            and target.value.id == s.target.id
            and isinstance(target.slice, ast.Constant)
            and isinstance(target.slice.value, str)
            and target.slice.value != "params"
            and not any(isinstance(n, ast.Name) and n.id == s.target.id for n in ast.walk(x.value))
        ):
            return None
        values.append(x.value)
    return over.value, values


def learning_rate(e: ast.expr) -> tuple[ast.expr, str] | None:
    """What a learning rate is read from, and its kind, for
    optimizer.param_groups[0]["lr"] and scheduler.get_last_lr()[0]."""
    if not isinstance(e, ast.Subscript):
        return None
    x = e.value
    if isinstance(e.slice, ast.Constant) and e.slice.value == "lr" and isinstance(x, ast.Subscript):
        first = isinstance(x.slice, ast.Constant) and x.slice.value == 0
        x = x.value
        if first and isinstance(x, ast.Attribute) and x.attr == "param_groups":
            return x.value, OPTIMIZER
    if (
        isinstance(x, ast.Call)
        and isinstance(x.func, ast.Attribute)
        and x.func.attr == "get_last_lr"
        and not x.args
    ):
        return x.func.value, SCHEDULER
    return None


def counts_parameters(e: ast.Call) -> ast.expr | None:
    """net.parameters(), for sum(p.numel() for p in net.parameters())."""
    if (
        len(e.args) != 1
        or e.keywords
        or not isinstance(e.args[0], (ast.GeneratorExp, ast.ListComp))
    ):
        return None
    gen = e.args[0].generators[0]
    if len(e.args[0].generators) != 1 or not isinstance(gen.target, ast.Name):
        return None
    p = gen.target.id
    if ast.unparse(e.args[0].elt) not in (f"{p}.numel()", f"{p}.nelement()"):
        return None
    return gen.iter if all(ast.unparse(t) == f"{p}.requires_grad" for t in gen.ifs) else None


def randint_bounds(e: ast.Call) -> tuple[ast.expr | None, ast.expr] | None:
    """The low, or None for 0, and the high of a torch.randint(...) that gives a
    list of ints."""
    if any(isinstance(a, ast.Starred) for a in e.args) or any(k.arg is None for k in e.keywords):
        return None
    given = {k.arg: k.value for k in e.keywords}
    args = list(e.args)
    size = given.get("size") or (args.pop() if len(args) in (2, 3) else None)
    if not (isinstance(size, (ast.Tuple, ast.List)) and len(size.elts) == 1):
        return None
    if isinstance(size.elts[0], ast.Starred):
        return None
    high = given.get("high") or (args.pop() if args else None)
    low = given.get("low") or (args.pop() if args else None)
    return None if high is None or args else (low, high)


def only_gone_over(fn: ast.FunctionDef) -> set[str]:
    """The names that fn only assigns and goes over: for i in ix, for i in
    ix.tolist(), len(ix) and ix.shape."""
    harmless = set()
    for n in ast.walk(fn):
        uses = []
        if isinstance(n, (ast.For, ast.comprehension)):
            uses = [n.iter]
            if isinstance(n.iter, ast.Call) and ast.unparse(n.iter.func) == "enumerate":
                uses = n.iter.args
        elif isinstance(n, ast.Call) and ast.unparse(n.func) == "len":
            uses = n.args
        elif isinstance(n, ast.Attribute) and n.attr in ("shape", "tolist"):
            uses = [n.value]
        harmless |= {id(x) for x in uses}
    names = {n.id for n in ast.walk(fn) if isinstance(n, ast.Name)}
    return names - {
        n.id
        for n in ast.walk(fn)
        if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Load) and id(n) not in harmless
    }


def tests_parameter(e: ast.expr, p: str) -> bool:
    """Whether e is a condition on a parameter p like p.dim() >= 2, or
    p.requires_grad, that can't fail."""
    if isinstance(e, ast.BoolOp):
        return all(tests_parameter(x, p) for x in e.values)
    if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
        return tests_parameter(e.operand, p)
    known = (f"{p}.dim()", f"{p}.ndim", f"{p}.numel()", f"{p}.requires_grad", f"len({p}.shape)")
    if isinstance(e, ast.Compare):
        return all(
            ast.unparse(x) in known or (isinstance(x, ast.Constant) and type(x.value) is int)
            for x in [e.left, *e.comparators]
        ) and not any(isinstance(o, (ast.In, ast.NotIn)) for o in e.ops)
    return ast.unparse(e) in known
