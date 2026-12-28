"""Module classes whose constructor takes more than numbers, as plain ones.

ResNet's __init__ takes the class of its blocks, a list with the number of
blocks in each layer, and a function that may be None, and it builds its
layers in a method that changes self.inplanes from call to call. None of that
is left once the constructor has run: a ResNet is then some modules, whose
sizes are arithmetic on the ints it was given.

So __init__ is run here on symbols, before anything is translated. An int
stands for itself. What has a few possible values is a choice, and __init__ is
run for each: the class that a Type[...] parameter is, whether an Optional
one is None, and a bool that decides an `if`. Each run leaves a class of its
own, a specialisation such as BasicBlock[downsample=None], whose __init__ only
makes modules from ints, like those the translator knows. Calls to the class
go to the specialisation that their arguments select.

This only rewrites the program. What it leaves is checked like any other, so
that each constructor call is, with the ints it gets here."""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable
from dataclasses import dataclass, field
from typing import TYPE_CHECKING, Any, Union

from .signatures import FrontendError, is_none, last_name, optional_inner

if TYPE_CHECKING:
    from .translate import Translator

# a class that has more specialisations than this isn't supported
MAX_SPECIALISATIONS = 64
# a loop over a constant range is unrolled, if its iterations differ, up to
MAX_UNROLLED = 64
SEQUENTIAL = "torch.nn.Sequential"
# loops over these only see modules and parameters that exist already
WALKS = {"modules", "named_modules", "children", "parameters", "named_parameters"}


# ---- values: an expression over __init__'s int parameters, or one of these ----


@dataclass
class ClassValue:
    """A module class."""

    expr: ast.expr  # as written, e.g. nn.BatchNorm2d
    name: str  # what tells it from others


@dataclass
class ListValue:
    """A list made here. An item may be *[C(...) for _ in range(n)]."""

    items: list[Any]


@dataclass
class ListParam:
    """A list of ints or bools that __init__ is given."""

    name: str
    kind: str  # "int" or "bool"


@dataclass
class FunctionParam:
    """A Callable that __init__ is given."""

    name: str


@dataclass
class MethodValue:
    """self.f, for a method f of the class."""

    fn: ast.FunctionDef


Value = Union[ast.expr, ClassValue, ListValue, ListParam, FunctionParam, MethodValue]


class NeedChoice(Exception):
    """__init__ does different things for the options of key."""

    def __init__(self, key: str, options: list[str]):
        super().__init__(key)
        self.key, self.options = key, options


class Raises(Exception):
    """__init__ raises, whatever the ints are."""

    def __init__(self, stmt: ast.AST, what: str):
        super().__init__(what)
        self.stmt, self.what = stmt, what


# ---- what running __init__ leaves ----


@dataclass
class Leaf:
    """One run of __init__."""

    params: list[tuple[ast.arg, ast.expr | None]] = field(default_factory=list)
    body: list[ast.stmt] = field(default_factory=list)
    functions: dict[str, ast.expr] = field(default_factory=dict)  # Callable annotations
    lengths: dict[str, tuple[int, bool]] = field(default_factory=dict)
    raises: Raises | None = None
    name: str = ""

    def key(self) -> str:
        """The same for runs that a call needn't tell apart."""
        if self.raises is not None:
            return f"raises:{self.raises.what}"
        return repr((self.lengths, self.made()))

    def made(self) -> str:
        """The same for runs that leave the same class, from other arguments."""
        parts = [ast.dump(a) + (ast.dump(d) if d else "") for a, d in self.params]
        return repr((parts, [ast.dump(s) for s in self.body], list(self.functions)))


@dataclass
class Node:
    """A choice, and what each of its options leads to."""

    choice: str
    options: dict[str, Node | Leaf]

    def key(self) -> str:
        return repr((self.choice, {o: x.key() for o, x in self.options.items()}))


@dataclass
class Param:
    arg: ast.arg
    default: ast.expr | None
    kind: str  # "class", "function", "ints", "bools" or "plain"
    optional: bool
    options: list[str] = field(default_factory=list)  # a class's possible values


@dataclass
class Generic:
    """A module class to specialise."""

    node: ast.ClassDef
    init: ast.FunctionDef
    self_name: str
    params: list[Param]
    constants: dict[str, ast.Constant]
    methods: dict[str, ast.FunctionDef]
    tree: Node | Leaf | None = None  # None until it's been run, or if that failed
    running: bool = False
    error: FrontendError | None = None
    # the methods that __init__ runs, whose statements are in its body
    inlined: set[str] = field(default_factory=set)
    leaves: list[Leaf] = field(default_factory=list)

    def raising(self) -> list[Leaf]:
        """The runs that always raise."""
        out, todo = [], [self.tree]
        while todo:
            t = todo.pop(0)
            if isinstance(t, Node):
                todo += t.options.values()
            elif t is not None and t.raises is not None:
                out.append(t)
        return out


NONE_OPTION, GIVEN = "None", "given"
CONTAINERS = {"List", "list", "Sequence", "Tuple", "tuple"}


class Specialiser:
    def __init__(self, t: Translator, tree: ast.Module):
        self.t = t
        self.generics: dict[str, Generic] = {}
        self.names: set[str] = set()  # the specialisations
        # self.x = an nn.Sequential made here, whatever the file imports
        t.aliases["(Sequential)"] = SEQUENTIAL
        self.classes = {
            n.name: n for n in tree.body if isinstance(n, ast.ClassDef) and t.is_module_def(n)
        }
        for name, node in self.classes.items():
            g = self.generic(node)
            if g is not None:
                self.generics[name] = g

    # ---- finding them ----

    def generic(self, node: ast.ClassDef) -> Generic | None:
        """node, if its __init__ needs to be run."""
        from .translate import class_constants

        methods = {m.name: m for m in node.body if isinstance(m, ast.FunctionDef)}
        init = methods.get("__init__")
        if init is None or not (init.args.posonlyargs + init.args.args):
            return None
        a = init.args
        if a.vararg is not None or a.kwarg is not None or init.decorator_list:
            return None
        positional = a.posonlyargs + a.args
        defaults = [None] * (len(positional) - len(a.defaults)) + list(a.defaults)
        specs = list(zip(positional, defaults))[1:] + list(zip(a.kwonlyargs, a.kw_defaults))
        params = [self.param(arg, d) for arg, d in specs]
        g = Generic(
            node,
            init,
            positional[0].arg,
            params,
            class_constants(node, self.t.assigned_attributes),
            methods,
        )
        if any(p.kind != "plain" for p in params):
            return g
        for n in ast.walk(init):
            if not isinstance(n, ast.Call):
                continue
            if any(isinstance(x, ast.Starred) and isinstance(x.value, ast.Name) for x in n.args):
                if self.t.qualname(n.func) == SEQUENTIAL:
                    return g
            called = self.method_named(g, n.func)
            if called is not None and self.makes(g, called):
                return g
        return None

    def param(self, arg: ast.arg, default: ast.expr | None) -> Param:
        ann = arg.annotation
        inner = None if ann is None else optional_inner(ann)
        optional = inner is not None
        kind, options = "plain", []
        ann = inner or ann
        if isinstance(ann, ast.Subscript):
            base = last_name(ann.value)
            if base in ("Type", "type"):
                options = self.class_options(ann.slice)
                kind = "class" if options else "plain"
            elif base == "Callable":
                kind = "function"
            elif base in CONTAINERS:
                elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else [ann.slice]
                name = last_name(elts[0])
                more = len(elts) == 1 or (
                    isinstance(elts[1], ast.Constant) and elts[1].value is Ellipsis
                )
                if name in ("int", "bool") and more:
                    kind = name + "s"
        return Param(arg, default, kind, optional, options)

    def class_options(self, e: ast.expr) -> list[str]:
        """The classes in Type[C] or Type[Union[C, D]]; none if there's one
        that isn't known."""
        if isinstance(e, ast.Subscript) and last_name(e.value) == "Union":
            elts = e.slice.elts if isinstance(e.slice, ast.Tuple) else [e.slice]
        elif isinstance(e, ast.BinOp) and isinstance(e.op, ast.BitOr):
            left, right = self.class_options(e.left), self.class_options(e.right)
            return left + right if left and right else []
        else:
            elts = [e]
        values = [self.class_value(x) for x in elts]
        return [] if None in values else [v.name for v in values]

    def class_value(self, e: ast.expr) -> ClassValue | None:
        """The module class that e names at the top level of the file."""
        if isinstance(e, ast.Name) and e.id in self.classes:
            return ClassValue(e, e.id)
        q = self.t.qualname(e)
        if q is not None and q in self.t.stubs.classes:
            return ClassValue(e, ast.unparse(e))
        return None

    def option_class(self, name: str) -> ClassValue:
        value = self.class_value(ast.parse(name, mode="eval").body)
        assert value is not None
        return value

    def method_named(self, g: Generic, f: ast.expr) -> ast.FunctionDef | None:
        """The method m that self.m is."""
        if (
            isinstance(f, ast.Attribute)
            and isinstance(f.value, ast.Name)
            and f.value.id == g.self_name
        ):
            return g.methods.get(f.attr)
        return None

    def makes(self, g: Generic, fn: ast.FunctionDef) -> bool:
        """Whether a method makes a module or assigns an attribute of self."""
        me = fn.args.args[0].arg if fn.args.args else None
        for n in ast.walk(fn):
            if isinstance(n, ast.Call) and self.class_value(n.func) is not None:
                return True
            if (
                isinstance(n, ast.Attribute)
                and isinstance(n.ctx, ast.Store)
                and isinstance(n.value, ast.Name)
                and n.value.id == me
            ):
                return True
        return False

    # ---- running __init__ for every choice ----

    def run(self, g: Generic, e: ast.AST) -> Node | Leaf:
        if g.tree is not None:
            return g.tree
        name = g.node.name
        if g.error is not None:
            raise FrontendError(f"what `{name}.__init__` makes isn't known (see its error)", e)
        if g.running:
            raise FrontendError(f"`{name}` is made of itself", e)
        g.running = True
        try:
            tree = self.explore(g, {}, [0])
        except FrontendError as err:
            g.error = err
            raise
        finally:
            g.running = False
        self.label(g, tree, {}, {})
        g.tree = tree
        return tree

    def explore(self, g: Generic, choices: dict[str, str], count: list[int]) -> Node | Leaf:
        try:
            count[0] += 1
            if count[0] > 4 * MAX_SPECIALISATIONS:
                raise FrontendError(
                    f"`{g.node.name}.__init__` has too many cases: at most "
                    f"{MAX_SPECIALISATIONS} are checked",
                    g.init,
                )
            return Run(self, g, choices).leaf()
        except NeedChoice as need:
            key, names = need.key, need.options
        assert key not in choices
        options = {o: self.explore(g, {**choices, key: o}, count) for o in names}
        # a choice that makes no difference, like None for a class that __init__
        # then replaces by its default
        trees = list(options.values())
        if all(x.key() == trees[0].key() for x in trees):
            return trees[0]
        return Node(key, options)

    def label(
        self, g: Generic, t: Node | Leaf, path: dict[str, str], known: dict[str, Leaf]
    ) -> None:
        """Name each class that's left, like ResNet[block=Bottleneck]."""
        if isinstance(t, Node):
            for o, child in t.options.items():
                self.label(g, child, {**path, t.choice: o}, known)
            return
        parts = []
        for p in g.params:
            n = p.arg.arg
            entries = {int(k[len(n) + 1 : -1]): o for k, o in path.items() if k.startswith(n + "[")}
            if entries:
                shown = [entries.get(i, "_") for i in range(max(entries) + 1)]
                parts.append(f"{n}=[{','.join(shown)}]")
            elif n in path:
                parts.append(f"{n}={path[n]}")
        t.name = f"{g.node.name}[{','.join(parts)}]" if parts else g.node.name
        if t.raises is not None:
            return
        first = known.setdefault(t.made(), t)
        t.name = first.name
        if first is t:
            self.names.add(t.name)
            g.leaves.append(t)

    # ---- calls ----

    def construct(
        self, g: Generic, call: ast.Call, env: dict[str, Value], caller: Evaluator
    ) -> ast.Call:
        """A call to g's class with these arguments, as one to the
        specialisation that they select."""
        name = g.node.name
        tree = self.run(g, call)

        def static(key: str) -> str:
            p = next((p for p in g.params if key == p.arg.arg), None)
            if p is None:
                # an entry of a list of bools
                base, _, i = key.partition("[")
                v = self.item(env[base], int(i[:-1]), base, call)
            else:
                v = env[key]
            if p is not None and (p.optional or p.kind != "plain"):
                if isinstance(v, ast.expr) and p.optional and caller.is_none(v):
                    return NONE_OPTION
                if p.kind != "class":
                    return GIVEN
                if isinstance(v, ClassValue) and v.name in p.options:
                    return v.name
                raise FrontendError(
                    f"`{key}` of `{name}` must be one of the classes "
                    + ", ".join(f"`{o}`" for o in p.options),
                    call,
                )
            if isinstance(v, ast.Constant) and isinstance(v.value, bool):
                return str(v.value)
            if isinstance(v, ast.Name):
                return caller.ask(v.id)
            raise FrontendError(
                f"`{key}` of `{name}` decides what it's made of, so it must be True or False here",
                call,
            )

        while isinstance(tree, Node):
            tree = tree.options[static(tree.choice)]
        if tree.raises is not None:
            raise Raises(tree.raises.stmt, tree.raises.what)
        for p, (n, exact) in tree.lengths.items():
            self.check_length(env[p], n, exact, p, call)
        keywords = []
        given: dict[str, ast.expr] = {}
        for arg, _ in tree.params:
            key, _, i = arg.arg.partition("[")
            v = env[key] if not i else self.item(env[key], int(i[:-1]), key, call)
            given[arg.arg] = expr_of(v, call)
        # its asserts, and each `if ...: raise`, with these arguments
        for s in tree.body:
            if isinstance(s, (ast.If, ast.Assert)):
                test = replace_names(s.test, given)
                holds = truth(test)
                if holds is isinstance(s, ast.If):
                    stop = s.body[0] if isinstance(s, ast.If) else s
                    raise Raises(stop, raised(stop))
                if holds is None:
                    left = copy.copy(s)
                    left.test = test
                    caller.requires(left)
        for p in tree.functions:
            given[p] = expr_of(env[p], call)
        for key, v in given.items():
            keywords.append(ast.keyword(key, v))
        func = ast.copy_location(ast.Name(tree.name, ast.Load()), call.func)
        return ast.copy_location(ast.Call(func, [], keywords), call)

    def item(self, v: Value, i: int, name: str, e: ast.AST) -> Value:
        if isinstance(v, ListParam):
            return ast.copy_location(ast.Name(f"{v.name}[{i}]", ast.Load()), e)
        if isinstance(v, ListValue) and not any(isinstance(x, ast.Starred) for x in v.items):
            if i < len(v.items):
                return v.items[i]
            raise FrontendError(f"`{name}` needs more than {i} items, and has {len(v.items)}", e)
        raise FrontendError(f"`{name}` must be a list written out here", e)

    def check_length(self, v: Value, n: int, exact: bool, name: str, e: ast.AST) -> None:
        if isinstance(v, ast.expr) and is_none(v):
            return
        if isinstance(v, ListParam):
            raise FrontendError(f"passing `{v.name}` on, a list, isn't supported yet", e)
        if not isinstance(v, ListValue) or any(isinstance(x, ast.Starred) for x in v.items):
            raise FrontendError(f"`{name}` must be a list written out here", e)
        if len(v.items) < n or (exact and len(v.items) != n):
            least = "" if exact else "at least "
            raise FrontendError(f"`{name}` needs {least}{n} items, and has {len(v.items)}", e)

    def arguments(self, g: Generic, call: ast.Call, ev: Callable[[ast.expr], Value]) -> dict:
        from .translate import bound_arguments

        fn = copy.copy(g.init)
        fn.name = g.node.name
        fn.args = copy.copy(g.init.args)
        if fn.args.posonlyargs:
            fn.args.posonlyargs = fn.args.posonlyargs[1:]
        else:
            fn.args.args = fn.args.args[1:]
        defaults = {p.arg.arg: p.default for p in g.params}
        env = bound_arguments(fn, call)
        top = Outside(self, set())
        # a default is evaluated where the class is defined
        return {n: top.eval(x) if x is defaults.get(n) else ev(x) for n, x in env.items()}

    # ---- the program ----

    def class_defs(self, g: Generic) -> list[ast.ClassDef]:
        """The classes that g stands for, once it's been run."""
        out = []
        for leaf in g.leaves:
            args = ast.arguments([], [ast.arg(g.self_name, None)], None, [], [], None, [])
            args.kwonlyargs = [a for a, _ in leaf.params]
            args.kw_defaults = [d for _, d in leaf.params]
            init = copy.copy(g.init)
            init.args, init.body = args, copy.deepcopy(leaf.body) or [ast.Pass()]
            node = copy.copy(g.node)
            node.name = leaf.name
            node.body = [
                init if s is g.init else copy.deepcopy(s)
                for s in g.node.body
                if not (isinstance(s, ast.FunctionDef) and s.name in g.inlined)
            ]
            out.append(node)
        return out

    def rewrite(self, fn: ast.FunctionDef) -> ast.FunctionDef:
        """fn, with its calls to generic classes as calls to specialisations."""
        from .translate import all_args, assigned_names

        params = {a.arg for a in all_args(fn)} | assigned_names(fn.body)
        outside = Outside(self, params)
        found = [False]

        class Calls(ast.NodeTransformer):
            def visit_Call(calls, n: ast.Call) -> ast.AST:
                if isinstance(n.func, ast.Name) and n.func.id in outside.generics():
                    found[0] = True
                    return expr_of(outside.eval(n), n)
                return calls.generic_visit(n)

        new = Calls().visit(copy.deepcopy(fn))
        if not found[0]:
            return fn
        # -> ResNet: the one it returns
        if isinstance(fn.returns, ast.Name) and fn.returns.id in self.generics:
            for s in new.body:
                if isinstance(s, ast.Return) and isinstance(s.value, ast.Call):
                    if isinstance(s.value.func, ast.Name):
                        new.returns = ast.copy_location(
                            ast.Name(s.value.func.id, ast.Load()), fn.returns
                        )
        return new


class Evaluator:
    """Evaluates expressions, where names have values."""

    def __init__(self, sp: Specialiser):
        self.sp = sp
        self.env: dict[str, Value] = {}

    def ask(self, name: str) -> str:
        """The caller's choice for a bool that it doesn't know."""
        raise FrontendError(f"`{name}` must be True or False here, for what it's passed to")

    def attribute(self, e: ast.Attribute) -> Value | None:
        return None

    def method(self, e: ast.Call, fn: ast.FunctionDef) -> Value:
        raise NotImplementedError

    def requires(self, s: ast.If | ast.Assert) -> None:
        """What a class made here needs, said by a statement of its __init__
        about the values it's given. The checker says so at the call."""

    def eval(self, e: ast.expr) -> Value:
        if isinstance(e, ast.Constant):
            return e
        if isinstance(e, ast.Name):
            if e.id in self.env:
                return self.env[e.id]
            return self.sp.class_value(e) or e
        if isinstance(e, ast.Attribute):
            return self.eval_attribute(e)
        if isinstance(e, ast.Subscript):
            v = self.eval(e.value)
            i = self.eval(e.slice)
            if isinstance(v, (ListParam, ListValue)):
                if not (isinstance(i, ast.Constant) and type(i.value) is int and i.value >= 0):
                    raise FrontendError(
                        f"a list can only be indexed by a number here: `{ast.unparse(e)}`", e
                    )
                return self.item(v, i.value, e)
            return at(ast.Subscript(expr_of(v, e), expr_of(i, e), ast.Load()), e)
        if isinstance(e, ast.Call):
            return self.eval_call(e)
        if isinstance(e, (ast.List, ast.Tuple)):
            items: list[Any] = []
            for x in e.elts:
                if isinstance(x, ast.Starred):
                    items += self.spliced(x)
                else:
                    items.append(self.eval(x))
            if isinstance(e, ast.List):
                return ListValue(items)
            return at(ast.Tuple([expr_of(x, e) for x in items], ast.Load()), e)
        if isinstance(e, ast.UnaryOp):
            return fold(at(ast.UnaryOp(e.op, self.expr(e.operand)), e))
        if isinstance(e, ast.BinOp):
            return fold(at(ast.BinOp(self.expr(e.left), e.op, self.expr(e.right)), e))
        if isinstance(e, ast.BoolOp):
            # the value is one of the operands: the first that decides it, or
            # the last
            stop = isinstance(e.op, ast.Or)
            values: list[ast.expr] = []
            for i, x in enumerate(e.values):
                v = self.eval(x)
                b, is_last = truth(v), i == len(e.values) - 1
                if (b is stop or is_last) and not values:
                    return v
                if b is None or b is stop or is_last:
                    values.append(expr_of(v, e))
                if b is stop:
                    break
            return at(ast.BoolOp(e.op, values), e)
        if isinstance(e, ast.Compare):
            return self.eval_compare(e)
        if isinstance(e, ast.IfExp):
            test = self.test(e.test)
            if isinstance(test, bool):
                return self.eval(e.body if test else e.orelse)
            return at(ast.IfExp(test, self.expr(e.body), self.expr(e.orelse)), e)
        if isinstance(e, ast.ListComp):
            return self.eval_comprehension(e)
        if isinstance(e, (ast.JoinedStr, ast.Dict)) and not any(
            isinstance(n, ast.Name) and n.id in self.env for n in ast.walk(e)
        ):
            return e
        if isinstance(e, ast.JoinedStr):
            return at(ast.Constant("..."), e)  # only a message
        raise FrontendError(f"`{ast.unparse(e)}` isn't supported in this `__init__` yet", e)

    def expr(self, e: ast.expr) -> ast.expr:
        return expr_of(self.eval(e), e)

    def item(self, v: ListParam | ListValue, i: int, e: ast.AST) -> Value:
        return self.sp.item(v, i, v.name if isinstance(v, ListParam) else "the list", e)

    def eval_attribute(self, e: ast.Attribute) -> Value:
        found = self.attribute(e)
        if found is not None:
            return found
        v = self.eval(e.value)
        if isinstance(v, ClassValue):
            node = self.sp.classes.get(v.name)
            if node is not None:
                from .translate import class_constants

                constant = class_constants(node, self.sp.t.assigned_attributes).get(e.attr)
                if constant is not None:
                    return at(ast.Constant(constant.value), e)
            raise FrontendError(f"`{ast.unparse(e)}` isn't known", e)
        whole = self.sp.class_value(e)
        return whole or at(ast.Attribute(expr_of(v, e), e.attr, ast.Load()), e)

    def eval_compare(self, e: ast.Compare) -> Value:
        values = [self.eval(x) for x in [e.left, *e.comparators]]
        if len(e.ops) == 1 and isinstance(e.ops[0], (ast.Is, ast.IsNot)):
            a, b = values
            none = [isinstance(x, ast.expr) and is_none(x) for x in values]
            if any(none):
                other = b if none[0] else a
                same = all(none) or (isinstance(other, ast.expr) and self.is_none(other))
                return boolean(same == isinstance(e.ops[0], ast.Is), e)
            if isinstance(a, ClassValue) and isinstance(b, ClassValue):
                return boolean((a.name == b.name) == isinstance(e.ops[0], ast.Is), e)
        if len(e.ops) == 1 and all(isinstance(v, ClassValue) for v in values):
            if isinstance(e.ops[0], (ast.Eq, ast.NotEq)):
                same = values[0].name == values[1].name
                return boolean(same == isinstance(e.ops[0], ast.Eq), e)
        xs = [expr_of(v, e) for v in values]
        return fold(at(ast.Compare(xs[0], e.ops, xs[1:]), e))

    def is_none(self, e: ast.expr) -> bool:
        """Whether a value is None."""
        if isinstance(e, (ast.Constant, ast.BinOp, ast.UnaryOp, ast.Compare)):
            return is_none(e)
        if isinstance(e, ast.Call) and not isinstance(e.func, ast.Attribute):
            if ast.unparse(e.func) in ("int", "min", "max", "len", "range", "(Sequential)"):
                return False
        if isinstance(e, ast.Call) and (
            self.sp.class_value(e.func) is not None
            or (isinstance(e.func, ast.Name) and e.func.id in self.sp.names)
        ):
            return False
        raise FrontendError(f"whether `{ast.unparse(e)}` is None isn't known here", e)

    def spliced(self, x: ast.Starred) -> list[Any]:
        """What *x adds to a call's arguments or to a list."""
        v = self.eval(x.value)
        if isinstance(v, ListValue):
            return v.items
        return [at(ast.Starred(expr_of(v, x), ast.Load()), x)]

    def eval_comprehension(self, e: ast.ListComp) -> Value:
        """[C(...) for i in range(n)]."""
        if len(e.generators) != 1 or not isinstance(e.generators[0].target, ast.Name):
            raise FrontendError(f"`{ast.unparse(e)}` isn't supported in this `__init__` yet", e)
        gen = e.generators[0]
        saved = dict(self.env)
        self.free(gen.target.id, e)
        try:
            over = self.eval(gen.iter)
            elt = self.expr(e.elt)
            ifs = [self.expr(x) for x in gen.ifs]
        finally:
            self.env = saved
        new = ast.comprehension(gen.target, expr_of(over, e), ifs, 0)
        comp = at(ast.ListComp(elt, [new]), e)
        # a list like any other, whose items are built alike
        if isinstance(over, ast.Call) and not ifs:
            return ListValue([at(ast.Starred(comp, ast.Load()), e)])
        return comp

    def free(self, name: str, e: ast.AST) -> None:
        """Let name stand for itself, as a loop's variable."""
        self.env.pop(name, None)
        for v in self.env.values():
            if isinstance(v, ast.expr) and any(
                isinstance(n, ast.Name) and n.id == name for n in ast.walk(v)
            ):
                raise FrontendError(f"`{name}` names both a loop's variable and a parameter", e)

    def test(self, e: ast.expr) -> bool | ast.expr:
        """Whether e holds, or what's left of it if that isn't known."""
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            t = self.test(e.operand)
            return not t if isinstance(t, bool) else at(ast.UnaryOp(e.op, t), e)
        if isinstance(e, ast.BoolOp):
            stop = isinstance(e.op, ast.Or)
            values = []
            for x in e.values:
                t = self.test(x)
                if t is stop:
                    return stop  # whatever those before it are
                if not isinstance(t, bool):
                    values.append(t)
            if not values:
                return not stop
            return values[0] if len(values) == 1 else at(ast.BoolOp(e.op, values), e)
        v = self.eval(e)
        b = truth(v)
        return expr_of(v, e) if b is None else b

    def eval_call(self, e: ast.Call) -> Value:
        if any(k.arg is None for k in e.keywords):
            raise FrontendError("`**` in calls isn't supported", e)
        f = self.eval(e.func)
        if isinstance(f, MethodValue):
            return self.method(e, f.fn)
        if isinstance(f, ClassValue) and f.name in self.sp.generics:
            g = self.sp.generics[f.name]
            env = self.sp.arguments(g, e, self.eval)
            return self.sp.construct(g, e, env, self)
        if isinstance(e.func, ast.Name) and e.func.id not in self.env and len(e.args) == 1:
            if e.func.id == "len":
                v = self.eval(e.args[0])
                if isinstance(v, (ListValue, ListParam)):
                    return self.length(v, e)
            if e.func.id in ("list", "tuple") and not e.keywords:
                v = self.eval(e.args[0])
                if isinstance(v, (ListValue, ListParam)):
                    return ListValue(list(v.items)) if isinstance(v, ListValue) else v
        args: list[Any] = []
        for x in e.args:
            args += self.spliced(x) if isinstance(x, ast.Starred) else [self.eval(x)]
        keywords = [ast.keyword(k.arg, self.expr(k.value)) for k in e.keywords]
        func = f.expr if isinstance(f, ClassValue) else expr_of(f, e)
        # nn.ModuleList(layers), of a list that a loop filled
        exprs = [
            x.items[0].value
            if isinstance(x, ListValue)
            and len(x.items) == 1
            and isinstance(x.items[0], ast.Starred)
            else expr_of(x, e)
            for x in args
        ]
        return fold(at(ast.Call(func, exprs, keywords), e))

    def length(self, v: ListValue | ListParam, e: ast.AST) -> Value:
        if isinstance(v, ListValue) and not any(isinstance(x, ast.Starred) for x in v.items):
            return at(ast.Constant(len(v.items)), e)
        raise FrontendError("the length of this list isn't known", e)


class Outside(Evaluator):
    """Evaluates a call that isn't in a generic class's __init__: its names
    are only known to be what they are."""

    def __init__(self, sp: Specialiser, params: set[str]):
        super().__init__(sp)
        for n in params:
            self.env[n] = ast.Name(n, ast.Load())

    def generics(self) -> set[str]:
        return self.sp.generics.keys() - self.env.keys()

    def eval(self, e: ast.expr) -> Value:
        if isinstance(e, ast.Name) and e.id in self.env:
            return e
        return super().eval(e)


class Run(Evaluator):
    """One run of a class's __init__, given the choices so far."""

    def __init__(self, sp: Specialiser, g: Generic, choices: dict[str, str]):
        super().__init__(sp)
        self.g, self.choices = g, choices
        self.attributes: dict[str, Value] = {}
        self.out: list[tuple[str | None, Any, ast.stmt]] = []
        self.lengths: dict[str, tuple[int, bool]] = {}
        self.calls: list[str] = []
        self.me = g.self_name
        self.inlined: set[str] = set()
        self.borrowed: set[str] = set()  # the lists that a method was passed
        self.referred: set[str] = set()  # attributes that the code left reads

    # ---- parameters ----

    def choose(self, key: str, options: list[str]) -> str:
        if key not in self.choices:
            raise NeedChoice(key, options)
        return self.choices[key]

    def ask(self, name: str) -> str:
        if self.flag(name):
            return self.choose(name, ["True", "False"])
        return super().ask(name)

    def flag(self, name: str) -> bool:
        """Whether name is a bool that __init__ is given."""
        base = name.partition("[")[0]
        p = next((p for p in self.g.params if p.arg.arg == base), None)
        if p is None:
            return False
        if p.kind == "bools":
            return base != name
        return p.kind == "plain" and last_name(p.arg.annotation) == "bool"

    def leaf(self) -> Leaf:
        for p in self.g.params:
            n = p.arg.arg
            name: Value = at(ast.Name(n, ast.Load()), p.arg)
            if p.kind == "ints" or p.kind == "bools":
                name = ListParam(n, p.kind[:-1])
            elif p.kind == "function":
                name = FunctionParam(n)
            self.env[n] = name
        try:
            self.block(self.g.init.body)
        except Raises as r:
            return Leaf(raises=r)
        finally:
            self.g.inlined |= self.inlined
        leaf = Leaf(body=self.body(), lengths=self.lengths)
        used = {n.id for s in leaf.body for n in ast.walk(s) if isinstance(n, ast.Name)}
        top = Outside(self.sp, set())
        for p in self.g.params:
            n = p.arg.arg
            if n in self.choices and self.choices[n] != GIVEN:
                continue  # its value is written out
            if p.kind == "class":
                continue
            if p.kind == "function":
                if n not in self.choices:
                    self.choose(n, [NONE_OPTION, GIVEN] if p.optional else [GIVEN])
                ann = p.arg.annotation
                leaf.functions[n] = (optional_inner(ann) or ann) if p.optional else ann
                continue
            if p.kind in ("ints", "bools"):
                for i in range(self.lengths.get(n, (0, False))[0]):
                    key = f"{n}[{i}]"
                    if key not in self.choices and key in used:
                        ann = at(ast.Name(p.kind[:-1], ast.Load()), p.arg)
                        leaf.params.append((at(ast.arg(key, ann), p.arg), None))
                continue
            arg = p.arg
            if n in self.choices:  # an Optional that isn't None
                arg = at(ast.arg(n, optional_inner(p.arg.annotation)), p.arg)
            d = None if p.default is None else top.expr(p.default)
            leaf.params.append((arg, None if d is not None and arg is not p.arg else d))
        return leaf

    def read(self, name: str, e: ast.Name) -> Value:
        """A parameter, once what it is matters."""
        p = next((p for p in self.g.params if p.arg.arg == name), None)
        v = self.env[name]
        if p is None or not (
            isinstance(v, (ListParam, FunctionParam)) or (isinstance(v, ast.Name) and v.id == name)
        ):
            return v
        if p.kind == "class":
            options = ([NONE_OPTION] if p.optional else []) + p.options
            o = self.choose(name, options)
            return none(e) if o == NONE_OPTION else self.sp.option_class(o)
        if p.optional and p.kind != "plain":
            return none(e) if self.choose(name, [NONE_OPTION, GIVEN]) == NONE_OPTION else v
        if self.flag(name) and name in self.choices:
            return boolean(self.choices[name] == "True", e)
        if p.optional and name in self.choices:
            return none(e) if self.choices[name] == NONE_OPTION else v
        return v

    def eval(self, e: ast.expr) -> Value:
        if isinstance(e, ast.Name) and e.id == self.me:
            return at(ast.Name(self.g.self_name, ast.Load()), e)
        if isinstance(e, ast.Name) and e.id in self.env:
            return self.env[e.id] if self.calls else self.read(e.id, e)
        return super().eval(e)

    def is_none(self, e: ast.expr) -> bool:
        if isinstance(e, ast.Name):
            p = next((p for p in self.g.params if p.arg.arg == e.id), None)
            if p is not None and p.optional:
                return self.choose(e.id, [NONE_OPTION, GIVEN]) == NONE_OPTION
            return False  # an int
        return super().is_none(e)

    def item(self, v: ListParam | ListValue, i: int, e: ast.AST) -> Value:
        if isinstance(v, ListParam):
            n, exact = self.lengths.get(v.name, (0, False))
            if i >= n:
                if exact:
                    raise FrontendError(f"`{v.name}` has {n} items", e)
                self.lengths[v.name] = (i + 1, False)
            key = f"{v.name}[{i}]"
            if key in self.choices:
                return boolean(self.choices[key] == "True", e)
        return super().item(v, i, e)

    def length(self, v: ListValue | ListParam, e: ast.AST) -> Value:
        if isinstance(v, ListParam):
            n, exact = self.lengths.get(v.name, (0, False))
            if exact:
                return at(ast.Constant(n), e)
            return at(ast.Name(f"len({v.name})", ast.Load()), e)
        return super().length(v, e)

    # ---- self ----

    def attribute(self, e: ast.Attribute) -> Value | None:
        if not (isinstance(e.value, ast.Name) and e.value.id == self.me):
            return None
        if e.attr in self.attributes:
            v = self.attributes[e.attr]
            if isinstance(v, ast.Call):
                # a module, or an int that's only known to be one: the one made
                self.referred.add(e.attr)
                return at(
                    ast.Attribute(
                        at(ast.Name(self.g.self_name, ast.Load()), e), e.attr, ast.Load()
                    ),
                    e,
                )
            return v
        if e.attr in self.g.constants:
            return at(ast.Constant(self.g.constants[e.attr].value), e)
        fn = self.g.methods.get(e.attr)
        return None if fn is None or not self.sp.makes(self.g, fn) else MethodValue(fn)

    def method(self, e: ast.Call, fn: ast.FunctionDef) -> Value:
        """self.f(...): f's body is run here."""
        from .translate import bound_arguments

        if fn.name in self.calls or fn.name == "__init__":
            raise FrontendError(f"`{fn.name}` calls itself", e)
        if fn.decorator_list:
            raise FrontendError(f"`{fn.name}` has a decorator, so `__init__` can't call it", e)
        inner = copy.copy(fn)
        inner.args = copy.copy(fn.args)
        if not fn.args.args:
            raise FrontendError(f"`{fn.name}` needs a `self` parameter", e)
        inner.args.args = fn.args.args[1:]
        given = bound_arguments(inner, e)
        a = fn.args
        defaults = {id(d) for d in [*a.defaults, *a.kw_defaults] if d is not None}
        top = Outside(self.sp, set())
        env = {n: (top.eval(x) if id(x) in defaults else self.eval(x)) for n, x in given.items()}
        saved = self.env, self.me, self.borrowed
        self.env, self.me = env, fn.args.args[0].arg
        self.borrowed = {n for n, v in env.items() if isinstance(v, ListValue)}
        self.calls.append(fn.name)
        self.inlined.add(fn.name)
        try:
            result = self.block(fn.body)
        finally:
            self.calls.pop()
            self.env, self.me, self.borrowed = saved
        return none(e) if result is None else result

    def requires(self, s: ast.If | ast.Assert) -> None:
        """It's this __init__'s to need too, so that its callers know."""
        if not any(dump(x) == dump(s) for _, x, _ in self.out):
            self.out.append((None, s, s))

    # ---- statements ----

    def body(self) -> list[ast.stmt]:
        """The statements that remain: an attribute is assigned the last value
        it was given. A module made for nothing is still made."""
        last = {attr: i for i, (attr, _, _) in enumerate(self.out) if attr is not None}
        used: set[int] = set()
        for i, (attr, x, _) in enumerate(self.out):
            if attr is None and isinstance(x, ast.stmt) or last.get(attr) == i:
                used |= {id(n) for n in ast.walk(x) if n is not x or attr is not None}
        out: list[ast.stmt] = []
        for i, (attr, x, s) in enumerate(self.out):
            if attr is None and isinstance(x, ast.stmt):
                out.append(x)
                continue
            if attr is None or last[attr] != i:
                if not isinstance(x, ast.Call) or id(x) in used:
                    continue
                attr = f"(made on line {s.lineno})"
            target = at(
                ast.Attribute(at(ast.Name(self.g.self_name, ast.Load()), s), attr, ast.Store()), s
            )
            out.append(at(ast.Assign([target], x), s))
        return out

    def block(self, stmts: list[ast.stmt]) -> Value | None:
        """Run the statements. Gives what they return, if they do."""
        for s in stmts:
            returned = self.stmt(s)
            if returned is not None:
                return returned
        return None

    def stmt(self, s: ast.stmt) -> Value | None:
        from .translate import appended_to, is_docstring, is_super_init

        if isinstance(s, ast.Pass) or is_docstring(s) or is_super_init(s):
            return None
        if (isinstance(s, ast.Assign) and len(s.targets) == 1) or (
            isinstance(s, ast.AnnAssign) and s.value is not None
        ):
            value = self.eval(s.value)
            if isinstance(value, ListValue) and not isinstance(s.value, (ast.List, ast.ListComp)):
                copied = isinstance(s.value, (ast.BinOp, ast.Subscript, ast.Call))
                if not (copied and self.method_of(s.value) is None):
                    raise FrontendError(
                        f"`{first_line(s)}` gives a list a second name, which would change with it",
                        s,
                    )
            self.assign(s.targets[0] if isinstance(s, ast.Assign) else s.target, value, s)
            return None
        if isinstance(s, ast.AugAssign):
            x = copy.copy(s.target)
            x.ctx = ast.Load()
            old = self.eval(x)
            if isinstance(old, ListValue):
                more = self.eval(s.value)
                if isinstance(s.target, ast.Name):
                    self.own_list(s.target.id, s)
                if not isinstance(more, ListValue) or not isinstance(s.op, ast.Add):
                    raise FrontendError(f"`{ast.unparse(s)}` isn't supported here", s)
                self.assign(s.target, ListValue(old.items + more.items), s)
                return None
            value = fold(at(ast.BinOp(expr_of(old, s), s.op, self.expr(s.value)), s))
            self.assign(s.target, value, s)
            return None
        if isinstance(s, ast.Assert):
            t = self.test(s.test)
            if t is False:
                raise Raises(s, "AssertionError")
            if t is not True:
                self.out.append((None, at(ast.Assert(t, None), s), s))
            return None
        if isinstance(s, ast.Raise):
            raise Raises(s, raised(s))
        if isinstance(s, ast.If):
            return self.branch(s)
        if isinstance(s, ast.For):
            self.loop(s)
            return None
        if isinstance(s, ast.Return):
            return none(s) if s.value is None else self.eval(s.value)
        grown = appended_to(s)
        if grown is not None and isinstance(self.env.get(grown[0].id), ListValue):
            xs, items = grown
            self.own_list(xs.id, s)
            v = self.env[xs.id]
            self.env[xs.id] = ListValue(v.items + [self.eval(x) for x in items])
            return None
        if isinstance(s, ast.Expr) and isinstance(s.value, ast.Call):
            v = self.eval(s.value)
            if isinstance(v, ast.expr) and is_none(v):
                return None
            self.out.append((None, at(ast.Expr(expr_of(v, s)), s), s))
            return None
        raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)

    def method_of(self, e: ast.expr) -> MethodValue | None:
        """The method that e calls, if it's run here."""
        f = self.eval(e.func) if isinstance(e, ast.Call) else None
        return f if isinstance(f, MethodValue) else None

    def own_list(self, name: str, s: ast.stmt) -> None:
        """An error if a list to change is one that a method was passed."""
        if name in self.borrowed:
            raise FrontendError(f"`{name}` is the caller's list, so it can't be changed here", s)

    def assign(self, target: ast.expr, value: Value, s: ast.stmt) -> None:
        if isinstance(target, ast.Name):
            self.env[target.id] = value
            self.borrowed.discard(target.id)
            if isinstance(value, ast.Call):
                self.out.append((None, value, s))  # it's made, even if it isn't used
            return
        if (
            isinstance(target, ast.Attribute)
            and isinstance(target.value, ast.Name)
            and target.value.id == self.me
        ):
            if target.attr in self.referred:
                raise FrontendError(
                    f"`self.{target.attr}` is used and then assigned again, which isn't "
                    "supported yet",
                    s,
                )
            self.attributes[target.attr] = value
            if isinstance(value, FunctionParam):
                value = at(ast.Name(value.name, ast.Load()), s)
            if isinstance(value, ast.expr):
                self.out.append((target.attr, value, s))
            return
        if isinstance(target, ast.Tuple) and isinstance(value, (ast.Tuple, ListValue)):
            items = value.elts if isinstance(value, ast.Tuple) else value.items
            if len(items) == len(target.elts):
                for t, v in zip(target.elts, items):
                    self.assign(t, v, s)
                return
        raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)

    def branch(self, s: ast.If) -> Value | None:
        if self.inert(s.body) and self.inert(s.orelse):
            self.skipped(s)
            return None
        test = self.test(s.test)
        if not isinstance(test, bool):
            exact = self.exact_length(test)
            if exact is not None and only_raises(s):
                self.lengths[exact[0]] = (exact[1], True)
                return None
            if only_raises(s):
                self.out.append((None, at(ast.If(test, [s.body[0]], []), s), s))
                return None
            # a bool that __init__ is given: a choice
            for n in ast.walk(test):
                if isinstance(n, ast.Name) and self.flag(n.id) and n.id not in self.choices:
                    self.choose(n.id, ["True", "False"])
            raise FrontendError(
                f"`if {ast.unparse(s.test)}:` depends on the values of ints, so what "
                "`__init__` makes isn't known",
                s,
            )
        return self.block(s.body if test else s.orelse)

    def exact_length(self, test: ast.expr) -> tuple[str, int] | None:
        """The list and n, for len(xs) != n."""
        if (
            isinstance(test, ast.Compare)
            and isinstance(test.ops[0], ast.NotEq)
            and len(test.ops) == 1
            and isinstance(test.left, ast.Name)
            and test.left.id.startswith("len(")
            and isinstance(test.comparators[0], ast.Constant)
        ):
            return test.left.id[4:-1], test.comparators[0].value
        return None

    def inert(self, stmts: list[ast.stmt]) -> bool:
        """Whether statements only initialize weights, in place."""
        return all(self.inert_stmt(s) for s in stmts)

    def inert_stmt(self, s: ast.stmt) -> bool:
        if isinstance(s, ast.Pass):
            return True
        if isinstance(s, ast.If):
            return self.inert(s.body) and self.inert(s.orelse)
        if isinstance(s, ast.For):
            f = s.iter.func if isinstance(s.iter, ast.Call) else None
            return (
                isinstance(f, ast.Attribute)
                and f.attr in WALKS
                and isinstance(f.value, ast.Name)
                and f.value.id == self.me
                and not s.orelse
                and self.inert(s.body)
            )
        if isinstance(s, ast.Expr) and isinstance(s.value, ast.Call):
            q = self.sp.t.qualname(s.value.func) or ""
            return q.startswith("torch.nn.init.") and q.endswith("_")
        return False

    def skipped(self, s: ast.stmt) -> None:
        if any(isinstance(n, ast.Call) for n in ast.walk(s)):
            self.sp.t.note_once(
                s.lineno,
                f"`{first_line(s)}` isn't checked: it only sets weights in place, which leaves "
                "their shapes alone",
            )

    # ---- loops ----

    def loop(self, s: ast.For) -> None:
        if self.inert_stmt(s):
            self.skipped(s)
            return
        if s.orelse or not isinstance(s.target, ast.Name):
            raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)
        over = self.eval(s.iter)
        if isinstance(over, ListValue) and not any(isinstance(x, ast.Starred) for x in over.items):
            for v in over.items:
                self.iteration(s, v)
            return
        if not (
            isinstance(over, ast.Call)
            and isinstance(over.func, ast.Name)
            and over.func.id == "range"
            and 1 <= len(over.args) <= 2
        ):
            raise FrontendError(
                f"`__init__` can only loop over a range or a list made here: `{first_line(s)}`", s
            )
        before = self.snapshot()
        try:
            self.repeated(s, over)
        except Irregular as err:
            bounds = [x.value if isinstance(x, ast.Constant) else None for x in over.args]
            if None in bounds or len(range(*bounds)) > MAX_UNROLLED:
                raise FrontendError(str(err), s) from None
            self.restore(before)
            for i in range(*bounds):
                self.iteration(s, at(ast.Constant(i), s))

    def iteration(self, s: ast.For, value: Value) -> None:
        self.env[s.target.id] = value
        if self.block(s.body) is not None:
            raise FrontendError("`return` inside a loop isn't supported", s)

    def snapshot(self):
        return dict(self.env), dict(self.attributes), list(self.out), dict(self.lengths)

    def restore(self, saved) -> None:
        env, attributes, out, lengths = saved
        self.env, self.attributes = dict(env), dict(attributes)
        self.out, self.lengths = list(out), dict(lengths)

    def repeated(self, s: ast.For, over: ast.Call) -> None:
        """for i in range(n): xs.append(C(...)), where every iteration
        appends modules built alike: they're *[C(...) for i in range(n)]."""
        i = s.target.id
        start = self.snapshot()
        self.free(i, s)
        n_out = len(self.out)
        try:
            self.once(s)
        except Raises as r:
            # it raises if there's an iteration
            self.restore(start)
            low, high = (zero(s), over.args[0]) if len(over.args) == 1 else over.args
            some = fold(at(ast.Compare(low, [ast.Lt()], [high]), s))
            if truth(some) is True:
                raise
            if truth(some) is None:
                stop = r.stmt if isinstance(r.stmt, ast.Raise) else ast.Raise(None, None)
                self.out.append((None, at(ast.If(some, [at(stop, s)], []), s), s))
            return
        first = self.snapshot()
        appended: dict[str, list[Any]] = {}
        for n, v in self.env.items():
            old = start[0].get(n)
            if isinstance(old, ListValue) and isinstance(v, ListValue):
                if [dump(x) for x in v.items[: len(old.items)]] != [dump(x) for x in old.items]:
                    raise Irregular(f"the loop changes `{n}` in a way that isn't supported")
                appended[n] = v.items[len(old.items) :]
        self.once(s)
        bound = {n for n in self.env if n not in start[0]} | {i}
        for old, now, what in [
            (start[0], first[0], ""),
            (first[0], self.env, ""),
            (start[1], first[1], "self."),
            (first[1], self.attributes, "self."),
        ]:
            for n in now.keys() - (bound if not what else set()):
                if not what and n in appended:
                    continue
                if n not in old or dump(old[n]) != dump(now[n]):
                    raise Irregular(
                        f"`{what}{n}` isn't the same in each iteration of this loop, so what it "
                        "makes isn't known"
                    )
        for n, items in appended.items():
            second = self.env[n].items[len(first[0][n].items) :]
            if [dump(x) for x in second] != [dump(x) for x in items]:
                raise Irregular(f"the loop appends something else to `{n}` in each iteration")
        kept = {id(n) for xs in appended.values() for x in xs for n in walk(x)}
        needs = [x for _, x, _ in first[2][n_out:] if isinstance(x, (ast.If, ast.Assert))]
        if any(
            attr is not None or (x not in needs and id(x) not in kept)
            for attr, x, _ in first[2][n_out:]
        ) or any(isinstance(n, ast.Name) and n.id == i for x in needs for n in ast.walk(x.test)):
            raise Irregular("a loop in `__init__` can only append modules to a list")
        self.restore(start)
        low, high = (zero(s), over.args[0]) if len(over.args) == 1 else over.args
        some = fold(at(ast.Compare(low, [ast.Lt()], [high]), s))
        for x in needs if truth(some) is not False else []:
            # needed if there's an iteration
            if truth(some) is None:
                fails = x.test if isinstance(x, ast.If) else at(ast.UnaryOp(ast.Not(), x.test), x)
                stop = x.body[0] if isinstance(x, ast.If) else at(ast.Raise(None, None), x)
                x = at(ast.If(at(ast.BoolOp(ast.And(), [some, fails]), x), [stop], []), x)
            self.requires(x)
        for n, items in appended.items():
            if not items:
                continue
            exprs = [expr_of(x, s) for x in items]
            element = exprs[0]
            if len(exprs) > 1 or isinstance(element, ast.Starred):
                func = at(ast.Name("(Sequential)", ast.Load()), s)
                element = at(ast.Call(func, exprs, []), s)
            gen = ast.comprehension(ast.Name(i, ast.Store()), over, [], 0)
            comp = at(ast.ListComp(element, [gen]), element)
            star = at(ast.Starred(comp, ast.Load()), element)
            self.env[n] = ListValue(self.env[n].items + [star])
        # they're bound only if it ran
        for n in bound:
            self.env.pop(n, None)

    def once(self, s: ast.For) -> None:
        self.free(s.target.id, s)
        if self.block(s.body) is not None:
            raise FrontendError("`return` inside a loop isn't supported", s)


class Irregular(Exception):
    """A loop whose iterations aren't alike."""


# ---- expressions ----


def at(new, old):
    """new, where old is in the source."""
    if not hasattr(old, "lineno"):
        return new
    return ast.copy_location(new, old)


def none(e: ast.AST) -> ast.expr:
    return at(ast.Constant(None), e)


def zero(e: ast.AST) -> ast.expr:
    return at(ast.Constant(0), e)


def boolean(b: bool, e: ast.AST) -> ast.expr:
    return at(ast.Constant(b), e)


def dump(v: Any) -> str:
    if isinstance(v, ast.AST):
        return ast.dump(v)
    if isinstance(v, ClassValue):
        return f"class {v.name}"
    if isinstance(v, ListValue):
        return "[" + ", ".join(dump(x) for x in v.items) + "]"
    return repr(v)


def expr_of(v: Any, e: ast.AST) -> ast.expr:
    """A value as an expression."""
    if isinstance(v, ast.expr):
        return v
    if isinstance(v, ClassValue):
        return v.expr
    if isinstance(v, ListValue):
        return at(ast.List([expr_of(x, e) for x in v.items], ast.Load()), e)
    if isinstance(v, FunctionParam):
        return at(ast.Name(v.name, ast.Load()), e)
    if isinstance(v, ListParam):
        raise FrontendError(f"`{v.name}` is a list, which can only be indexed here", e)
    raise FrontendError(f"`{v.fn.name}` is a method; call it", e)


def walk(v: Any):
    return ast.walk(v) if isinstance(v, ast.AST) else ()


def number(e: ast.expr) -> int | float | None:
    """The value of a constant number or bool."""
    if isinstance(e, ast.Constant) and isinstance(e.value, (bool, int, float)):
        return e.value
    return None


def truth(v: Value) -> bool | None:
    """Whether a value is true, if that's known."""
    if isinstance(v, ast.Constant):
        return bool(v.value)
    if isinstance(v, (ClassValue, FunctionParam)):
        return True
    if isinstance(v, ListValue) and not any(isinstance(x, ast.Starred) for x in v.items):
        return bool(v.items)
    return None


ARITHMETIC = {
    ast.Add: lambda a, b: a + b,
    ast.Sub: lambda a, b: a - b,
    ast.Mult: lambda a, b: a * b,
    ast.FloorDiv: lambda a, b: a // b,
    ast.Mod: lambda a, b: a % b,
}
COMPARE = {
    ast.Eq: lambda a, b: a == b,
    ast.NotEq: lambda a, b: a != b,
    ast.Lt: lambda a, b: a < b,
    ast.LtE: lambda a, b: a <= b,
    ast.Gt: lambda a, b: a > b,
    ast.GtE: lambda a, b: a >= b,
}


def fold(e: ast.expr) -> ast.expr:
    """e, whose operands are already evaluated, computed if they're constants."""
    if isinstance(e, ast.UnaryOp):
        if isinstance(e.op, ast.Not):
            b = truth(e.operand)
            return e if b is None else boolean(not b, e)
        n = number(e.operand)
        if isinstance(e.op, ast.USub) and type(n) is int and n > 0:
            return e  # a literal, as the translator reads it
        return e
    if isinstance(e, ast.BinOp) and type(e.op) in ARITHMETIC:
        a, b = number(e.left), number(e.right)
        if isinstance(a, int) and isinstance(b, int):
            if b == 0 and isinstance(e.op, (ast.FloorDiv, ast.Mod)):
                return e
            n = ARITHMETIC[type(e.op)](int(a), int(b))
            return at(ast.Constant(n), e) if n >= 0 else e
        # n * 1 is n, for the ints that this has
        if isinstance(e.op, ast.Mult) and type(b) is int and b == 1:
            return e.left
        if isinstance(e.op, ast.Mult) and type(a) is int and a == 1:
            return e.right
        return e
    if isinstance(e, ast.Compare) and len(e.ops) == 1 and type(e.ops[0]) in COMPARE:
        a, b = number(e.left), number(e.comparators[0])
        if a is not None and b is not None:
            return boolean(COMPARE[type(e.ops[0])](a, b), e)
        # calls may give something else each time
        same = ast.dump(e.left) == ast.dump(e.comparators[0])
        if same and not any(isinstance(n, ast.Call) for n in ast.walk(e.left)):
            return boolean(COMPARE[type(e.ops[0])](0, 0), e)
    return e


def replace_names(e: ast.expr, env: dict[str, ast.expr]) -> ast.expr:
    """e with the names in env replaced, and folded."""

    class Names(ast.NodeTransformer):
        def visit_Name(self, n: ast.Name) -> ast.AST:
            return env.get(n.id, n)

        def visit_BoolOp(self, n: ast.BoolOp) -> ast.AST:
            values = [self.visit(v) for v in n.values]
            stop = isinstance(n.op, ast.Or)
            truths = [truth(v) for v in values]
            if stop in truths:
                return boolean(stop, n)
            rest = [v for v, b in zip(values, truths) if b is None]
            if not rest:
                return boolean(not stop, n)
            return rest[0] if len(rest) == 1 else at(ast.BoolOp(n.op, rest), n)

        def generic_visit(self, n: ast.AST) -> ast.AST:
            n = super().generic_visit(n)
            return fold(n) if isinstance(n, ast.expr) else n

    return Names().visit(copy.deepcopy(e))


def only_raises(s: ast.If) -> bool:
    return not s.orelse and len(s.body) == 1 and isinstance(s.body[0], ast.Raise)


def raised(s: ast.stmt) -> str:
    """What a raise statement raises, e.g. NotImplementedError."""
    if isinstance(s, ast.Assert):
        return "AssertionError"
    if isinstance(s, ast.Raise) and s.exc is not None:
        e = s.exc.func if isinstance(s.exc, ast.Call) else s.exc
        return ast.unparse(e)
    return "an exception"


def first_line(s: ast.stmt) -> str:
    lines = ast.unparse(s).splitlines()
    return lines[0] + (" ..." if len(lines) > 1 else "")
