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
import re
import struct
from collections.abc import Callable
from dataclasses import dataclass, field
from typing import TYPE_CHECKING, Any, Union

from . import conditions
from .signatures import FrontendError, is_none, last_name, optional_inner

if TYPE_CHECKING:
    from .translate import Translator

# a class that has more specialisations than this isn't supported
MAX_SPECIALISATIONS = 64
# a loop over a constant range is unrolled, if its iterations differ, up to
MAX_UNROLLED = 64
MAX_LISTED = 1000  # numbers in a list that's computed
SEQUENTIAL = "torch.nn.Sequential"
MODULE_LIST, MODULE = "torch.nn.ModuleList", "torch.nn.Module"
# loops over these only see modules and parameters that exist already
WALKS = {"modules", "named_modules", "children", "parameters", "named_parameters"}


# ---- values: an expression over __init__'s int parameters, or one of these ----


@dataclass
class ClassValue:
    """A module class, or a functools.partial of one, with keywords."""

    expr: ast.expr  # as written, e.g. nn.BatchNorm2d
    name: str  # what tells it from others
    partial_of: ClassValue | None = None

    def call(self, e: ast.Call) -> tuple[ClassValue, ast.Call]:
        """The class that calling this as in e makes a module of, and that call."""
        if self.partial_of is None:
            return self, e
        given = {k.arg for k in e.keywords}
        keywords = [k for k in self.expr.keywords if k.arg not in given]
        inner = at(ast.Call(self.partial_of.expr, e.args, keywords + e.keywords), e)
        return self.partial_of.call(inner)


@dataclass
class ListValue:
    """A list made here. An item may be *[C(...) for _ in range(n)]. It may stand
    for a tuple too, unless it's known to be a list."""

    items: list[Any]
    is_list: bool = field(default=False, compare=False)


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


@dataclass(eq=False)
class Modules:
    """An nn.ModuleList. It's changed in place, like Python's, so what's made
    of it sees what's appended later."""

    items: list[Any]


@dataclass(eq=False)
class Space:
    """nn.Module(), which only holds the modules it's assigned."""

    attrs: dict[str, Any]


Value = Union[
    ast.expr, ClassValue, ListValue, ListParam, FunctionParam, MethodValue, Modules, Space
]


@dataclass(eq=False)
class Kept:
    """An `if` that stays one, and what each branch makes, as in Run.out."""

    test: ast.expr
    body: list[tuple[str | None, Any, ast.stmt]]
    orelse: list[tuple[str | None, Any, ast.stmt]]


class NeedChoice(Exception):
    """__init__ does different things for the options of key."""

    def __init__(self, key: str, options: list[str]):
        super().__init__(key)
        self.key, self.options = key, options


class NeedValue(Exception):
    """What __init__ makes depends on the values of these parameters, so it's
    run for those that each caller gives. If it's soft, __init__ can also be
    run for each of its cases, so a caller needn't know them."""

    def __init__(self, names: list[str], soft: bool = False):
        super().__init__(", ".join(names))
        self.names, self.soft = names, soft


class Raises(Exception):
    """__init__ raises, whatever the ints are."""

    def __init__(self, stmt: ast.AST, what: str):
        super().__init__(what)
        self.stmt, self.what = stmt, what


# the value of a parameter that a caller doesn't know, for a soft NeedValue
SYMBOLIC = ast.Name("(symbolic)", ast.Load())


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
    conditions: dict[str, bool] = field(default_factory=dict)  # what it's chosen for
    # the attributes that methods can be run on: numbers, lists of them, and
    # modules, each by the name of the attribute that it's assigned to
    statics: dict[str, Any] = field(default_factory=dict)
    fixed: dict[str, Value] = field(default_factory=dict)  # by parameter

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
    length: int | None = None  # of a Tuple[int, int]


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
    used: set[str] = field(default_factory=set)  # the names of those that calls make
    # the parameters that decide the sizes in its methods' annotations
    sizes: list[str] = field(default_factory=list)
    # the conditions on ints that decide what it makes, by their keys
    tests: dict[str, ast.expr] = field(default_factory=dict)
    # what running it for some parameters' values, written out, gave: the
    # runs, or more parameters whose values it needs
    fixed: dict[tuple[tuple[str, str], ...], Node | Leaf | NeedValue] = field(default_factory=dict)

    def raising(self) -> list[Leaf]:
        """The runs that always raise."""
        out, todo = (
            [],
            [self.tree, *(t for t in self.fixed.values() if not isinstance(t, NeedValue))],
        )
        while todo:
            t = todo.pop(0)
            if isinstance(t, Node):
                todo += t.options.values()
            elif t is not None and t.raises is not None:
                out.append(t)
        return out


NONE_OPTION, GIVEN = "None", "given"
# the methods that change a list
CHANGING = ("append", "extend", "insert", "pop", "remove", "clear", "reverse", "sort")
CONTAINERS = {"List", "list", "Sequence", "Tuple", "tuple"}


class Specialiser:
    def __init__(self, t: Translator, tree: ast.Module):
        self.t, self.tree = t, tree
        self.generics: dict[str, Generic] = {}
        self.names: set[str] = set()  # the specialisations
        # self.x = an nn.Sequential made here, whatever the file imports
        t.aliases["(Sequential)"] = SEQUENTIAL
        t.aliases["(ModuleList)"] = MODULE_LIST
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
        g.sizes = self.sizes_depend(g)
        if any(p.kind != "plain" for p in params):
            return g
        if g.sizes:
            return g
        for n in ast.walk(init):
            if isinstance(n, ast.Assign) and any(isinstance(t, ast.Attribute) for t in n.targets):
                if isinstance(n.value, (ast.Tuple, ast.List)) and n.value.elts:
                    if not all(isinstance(x, ast.Constant) for x in n.value.elts):
                        return g  # self.size = (h, w)
            if not isinstance(n, ast.Call):
                continue
            q = self.t.qualname(n.func)
            if q == MODULE or (q == MODULE_LIST and n.args and isinstance(n.args[0], ast.List)):
                return g  # its methods are run on what it makes
            if any(isinstance(x, ast.Starred) and isinstance(x.value, ast.Name) for x in n.args):
                if self.t.qualname(n.func) == SEQUENTIAL:
                    return g
            called = self.method_named(g, n.func)
            if called is not None and self.makes(g, called):
                return g
        return None

    def sizes_depend(self, g: Generic) -> list[str]:
        """The parameters that decide a size that a method's annotation has:
        for {self.width}, those that may be None and the bools that the
        attribute depends on. A signature states one size, so there's another
        class for each choice of them."""
        read = set()
        for m in g.methods.values():
            params = [a.annotation for a in ast.walk(m.args) if isinstance(a, ast.arg)]
            for ann in [m.returns, *params]:
                for c in ast.walk(ann) if ann is not None else ():
                    if isinstance(c, ast.Constant) and isinstance(c.value, str):
                        read |= set(re.findall(r"\{[^}]*\bself\.(\w+)", c.value))
        if not read:
            return []
        # what each name depends on, directly or through what it's assigned
        on: dict[str, set[str]] = {
            p.arg.arg: {p.arg.arg}
            for p in g.params
            if p.kind == "plain"
            and p.arg.annotation is not None
            and (p.optional or last_name(p.arg.annotation) == "bool")
        }

        def names(e: ast.AST) -> set[str]:
            return {n.id for n in ast.walk(e) if isinstance(n, ast.Name)} | {
                f"self.{n.attr}" for n in ast.walk(e) if isinstance(n, ast.Attribute)
            }

        def under(e: ast.AST) -> set[str]:
            return set().union(*(on.get(n, ()) for n in names(e)))

        def visit(stmts: list[ast.stmt], tests: set[str]) -> None:
            for s in stmts:
                if isinstance(s, ast.If):
                    visit(s.body, tests | under(s.test))
                    visit(s.orelse, tests | under(s.test))
                elif isinstance(s, (ast.Assign, ast.AnnAssign)) and s.value is not None:
                    found = tests | under(s.value)
                    for t in s.targets if isinstance(s, ast.Assign) else [s.target]:
                        for n in names(t) - {g.self_name}:
                            on[n] = on.get(n, set()) | found

        visit(g.init.body, set())
        found = set().union(*(on.get(f"self.{a}", ()) for a in read))
        return [p.arg.arg for p in g.params if p.arg.arg in found]

    def param(self, arg: ast.arg, default: ast.expr | None) -> Param:
        ann = arg.annotation
        inner = None if ann is None else optional_inner(ann)
        optional = inner is not None
        kind, options, length = "plain", [], None
        ann = inner or ann
        if isinstance(ann, ast.Subscript):
            base = last_name(ann.value)
            if base in ("Type", "type"):
                options = self.class_options(ann.slice)
                # Type[nn.Module] is any class: one that a caller gives
                known = options or self.t.qualname(ann.slice) == MODULE
                kind = "class" if known else "plain"
            elif base == "Callable":
                kind = "function"
                elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else []
                if len(elts) == 2 and isinstance(elts[0], ast.Constant):
                    # Callable[..., nn.Module] is a class, or a partial of one
                    if elts[0].value is Ellipsis and self.t.qualname(elts[1]) == MODULE:
                        kind = "class"
            elif base in CONTAINERS:
                elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else [ann.slice]
                name = last_name(elts[0])
                more = len(elts) == 1 or (
                    isinstance(elts[1], ast.Constant) and elts[1].value is Ellipsis
                )
                if name in ("int", "bool") and more:
                    kind = name + "s"
                elif base in ("Tuple", "tuple"):
                    if all(last_name(x) == "int" for x in elts):
                        kind, length = "ints", len(elts)
        return Param(arg, default, kind, optional, options, length)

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
        if isinstance(e, ast.Call) and self.t.qualname(e.func) == "functools.partial":
            # partial(nn.LayerNorm, eps=1e-6), of settings written out
            of = self.class_value(e.args[0]) if len(e.args) == 1 else None
            if of is not None and all(
                k.arg is not None and number_of(k.value) is not None for k in e.keywords
            ):
                return ClassValue(e, re.sub(r"\s+", "", ast.unparse(e)), of)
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

    def run(
        self, g: Generic, e: ast.AST, given: Callable[[str], Value] | None = None
    ) -> Node | Leaf | None:
        """The runs of g's __init__. If they need the values of parameters,
        they're for what given gives, and None without it."""
        if g.tree is not None:
            return g.tree
        if () not in g.fixed:
            try:
                return self.run_for(g, e, {})
            except NeedValue as need:
                g.fixed[()] = need
        fixed: dict[str, Value] = {}
        key: tuple[tuple[str, str], ...] = ()
        while isinstance(found := g.fixed[key], NeedValue):
            if given is None:
                return None
            for n in found.names:
                try:
                    fixed[n] = given(n)
                except NeedValue as need:
                    if not found.soft:
                        raise
                    raise NeedValue(need.names, soft=True) from None
                except FrontendError:
                    if not found.soft:
                        raise
                    fixed[n] = SYMBOLIC
            key = tuple((n, show(v)) for n, v in fixed.items())
            if key not in g.fixed:
                try:
                    g.fixed[key] = self.run_for(g, e, fixed)
                except NeedValue as need:
                    g.fixed[key] = need
                except FrontendError as err:
                    if g.error is not err:
                        raise
                    self.t.unroll_errors.append((f"{g.node.name}.__init__", err))
                    raise self.unknown(g, e) from None
        return found

    def unknown(self, g: Generic, e: ast.AST) -> FrontendError:
        return FrontendError(f"what `{g.node.name}.__init__` makes isn't known (see its error)", e)

    def run_for(self, g: Generic, e: ast.AST, fixed: dict[str, Value]) -> Node | Leaf:
        name = g.node.name
        if g.error is not None:
            raise self.unknown(g, e)
        if g.running:
            raise FrontendError(f"`{name}` is made of itself", e)
        g.running = True
        try:
            tree = self.explore(g, {}, [0], fixed)
        except FrontendError as err:
            g.error = err
            raise
        finally:
            g.running = False
        known = [f"{n}={show(v)}" for n, v in fixed.items() if v is not SYMBOLIC]
        self.label(g, tree, {}, {}, known)
        if not fixed:
            g.tree = tree
        return tree

    def explore(
        self, g: Generic, choices: dict[str, str], count: list[int], fixed: dict[str, Value]
    ) -> Node | Leaf:
        try:
            count[0] += 1
            if count[0] > 4 * MAX_SPECIALISATIONS:
                raise FrontendError(
                    f"`{g.node.name}.__init__` has too many cases: at most "
                    f"{MAX_SPECIALISATIONS} are checked",
                    g.init,
                )
            return Run(self, g, choices, fixed).leaf()
        except NeedChoice as need:
            key, names = need.key, need.options
        assert key not in choices
        options = {o: self.explore(g, {**choices, key: o}, count, fixed) for o in names}
        # a choice that makes no difference, like None for a class that __init__
        # then replaces by its default
        trees = list(options.values())
        if all(x.key() == trees[0].key() for x in trees):
            return trees[0]
        return Node(key, options)

    def label(
        self,
        g: Generic,
        t: Node | Leaf,
        path: dict[str, str],
        known: dict[str, Leaf],
        fixed: list[str],
    ) -> None:
        """Name each class that's left, like ResNet[block=Bottleneck]."""
        if isinstance(t, Node):
            for o, child in t.options.items():
                self.label(g, child, {**path, t.choice: o}, known, fixed)
            return
        parts = list(fixed)
        for p in g.params:
            n = p.arg.arg
            entries = {int(k[len(n) + 1 : -1]): o for k, o in path.items() if k.startswith(n + "[")}
            if entries:
                shown = [entries.get(i, "_") for i in range(max(entries) + 1)]
                parts.append(f"{n}=[{','.join(shown)}]")
            elif n in path:
                parts.append(f"{n}={path[n]}")
        parts += [conditions.label(k, o == "True") for k, o in path.items() if k in g.tests]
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
        tree = self.run(g, call, lambda p: caller.constant(env[p], p, name, call))

        def static(key: str) -> str:
            if key in g.tests:
                given = {}
                for n in ast.walk(g.tests[key]):
                    if isinstance(n, ast.Name) and n.id.partition("[")[0] in env:
                        base, _, i = n.id.partition("[")
                        v = self.item(env[base], int(i[:-1]), base, call) if i else env[base]
                        given[n.id] = expr_of(v, call)
                test = replace_names(g.tests[key], given)
                holds = truth(test)
                return str(caller.decide(test, name, call) if holds is None else holds)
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
        g.used.add(tree.name)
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
            if is_need(s):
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

    def attribute_of(self, call: ast.Call, attr: str, v: ast.expr, e: ast.AST) -> Value | None:
        """What a specialisation's __init__ assigned to an attribute, for a
        module v that call made: its number, or a tuple of ints, where those
        that aren't known are attributes of v."""
        name = call.func.id if isinstance(call.func, ast.Name) else None
        leaf = next((x for g in self.generics.values() for x in g.leaves if x.name == name), None)
        if leaf is None:
            return None
        given = {k.arg: k.value for k in call.keywords}
        given |= {a.arg: d for a, d in leaf.params if d is not None and a.arg not in given}
        values = {
            s.targets[0].attr: s.value
            for s in leaf.body
            if isinstance(s, ast.Assign) and isinstance(s.targets[0], ast.Attribute)
        }

        def number(attr: str) -> ast.expr | None:
            """The int, over what the call is given."""
            if attr not in values or not is_int(values[attr]):
                return None
            names = {n.id for n in ast.walk(values[attr]) if isinstance(n, ast.Name)}
            if names - given.keys() - {"min", "max"}:
                return None
            return at(copy.copy(replace_names(values[attr], given)), e)

        items = leaf.statics.get(attr)
        if isinstance(items, ListValue):
            return ListValue(
                [
                    number(f"{attr}[{i}]") or at(ast.Attribute(v, f"{attr}[{i}]", ast.Load()), e)
                    for i in range(len(items.items))
                ]
            )
        return number(attr)

    def item(self, v: Value, i: int, name: str, e: ast.AST) -> Value:
        if isinstance(v, ListParam):
            return ast.copy_location(ast.Name(f"{v.name}[{i}]", ast.Load()), e)
        if isinstance(v, ast.Tuple):
            v = ListValue(list(v.elts))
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
        if isinstance(v, ast.Tuple):
            v = ListValue(list(v.elts))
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
            if any(not isinstance(v, ast.expr) for v in leaf.statics.values()):
                node.body = [
                    self.unrolled(g, leaf, s) if isinstance(s, ast.FunctionDef) else s
                    for s in node.body
                ]
            out.append(node)
        return out

    def changed(self, g: Generic) -> set[str]:
        """The attributes that are assigned after g's __init__, or by name in
        what isn't a method of the class that has them."""
        out = set()
        for node in self.tree.body:
            methods = [
                m
                for m in (node.body if isinstance(node, ast.ClassDef) else [])
                if isinstance(m, ast.FunctionDef) and (m.args.posonlyargs + m.args.args)
            ]
            own = {}  # what's assigned to self, in a class that isn't g's
            for m in methods:
                me = (m.args.posonlyargs + m.args.args)[0].arg
                for n in ast.walk(m):
                    if isinstance(n, ast.Attribute) and node is not g.node:
                        if isinstance(n.value, ast.Name) and n.value.id == me:
                            own[id(n)] = n
            made = {
                id(n)
                for m in methods
                if node is g.node and (m.name == "__init__" or m.name in g.inlined)
                for n in ast.walk(m)
            }
            out |= {
                n.attr
                for n in ast.walk(node)
                if isinstance(n, ast.Attribute)
                and isinstance(n.ctx, (ast.Store, ast.Del))
                and id(n) not in made
                and id(n) not in own
            }
        return out

    def unrolled(self, g: Generic, leaf: Leaf, fn: ast.FunctionDef) -> ast.FunctionDef:
        """A method, run on the modules that leaf made."""
        if fn.name == "__init__" or fn.decorator_list and not fn.args.args:
            return fn
        from .unroll import Unroller

        # an attribute that something else assigns isn't what __init__ left
        changed = self.changed(g)
        statics = {k: v for k, v in leaf.statics.items() if k not in changed}
        try:
            return Unroller(self.t, statics).method(fn)
        except FrontendError as err:
            name = f"{leaf.name}.{fn.name}"
            self.t.unroll_errors.append((name, err))
            # what calls it relies on its signature; it's an error already
            failed = copy.copy(fn)
            failed.body = [at(ast.Raise(None, None), fn.body[0])]
            return failed

    def rewrite(
        self, fn: ast.FunctionDef, within: ast.FunctionDef | None = None
    ) -> ast.FunctionDef:
        """fn, with its calls to generic classes as calls to specialisations. It
        may be a part of another function."""
        from .translate import all_args, assigned_names

        params = {a.arg for a in all_args(fn)} | assigned_names((within or fn).body)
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
        self.loose: set[str] = set()  # loops' variables that stand for themselves

    def ask(self, name: str) -> str:
        """The caller's choice for a bool that it doesn't know."""
        raise FrontendError(f"`{name}` must be True or False here, for what it's passed to")

    def paired(self, e: ast.expr) -> list[Value] | None:
        """The items of an enumerate(...) or a zip(...), if e is one, perhaps
        in a reversed(list(...))."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and not e.keywords):
            return None
        name = e.func.id
        if name in self.env or not e.args:
            return None
        if name in ("reversed", "list", "tuple") and len(e.args) == 1:
            items = self.paired(e.args[0])
            return items if items is None or name != "reversed" else items[::-1]
        if name not in ("enumerate", "zip") or (name == "enumerate" and len(e.args) != 1):
            return None
        parts = []
        for x in e.args:
            inner = self.paired(x)
            if inner is not None:
                parts.append(inner)
                continue
            v = self.eval(x)
            if isinstance(v, ListParam):
                self.needs([v])
            if isinstance(v, ast.Call) and isinstance(v.func, ast.Name) and v.func.id == "range":
                bounds = [number_of(a) for a in v.args]
                if any(type(b) is not int for b in bounds):
                    self.needs(v.args)
                    return None
                v = ListValue([at(ast.Constant(i), x) for i in range(*bounds)])
            items = v.elts if isinstance(v, ast.Tuple) else getattr(v, "items", None)
            if not isinstance(items, list) or any(isinstance(i, ast.Starred) for i in items):
                return None
            parts.append(items)
        if name == "enumerate":
            return [ListValue([at(ast.Constant(i), e), x]) for i, x in enumerate(parts[0])]
        return [ListValue(list(xs)) for xs in zip(*parts)]

    def constant(self, v: Value, p: str, name: str, e: ast.AST) -> Value:
        """The value given to a parameter p, which has to be known, since what
        the class called name makes depends on it."""
        items = v.elts if isinstance(v, ast.Tuple) else v.items if isinstance(v, ListValue) else [v]
        if all(
            isinstance(x, (ast.Constant, ClassValue)) or number_of(x) is not None for x in items
        ):
            if items == [v]:
                return v
            return ListValue(list(items), isinstance(v, ListValue) and v.is_list)
        self.needs(items)
        raise FrontendError(
            f"what `{name}` is made of depends on `{p}`, so its value must be written out here", e
        )

    def needs(self, values: list[Any]) -> None:
        """Ask for the values of the parameters in some that must be known."""

    def decide(self, test: ast.expr, name: str, e: ast.AST) -> bool:
        """The caller's choice for a test of ints that decides what the class
        called name makes."""
        raise FrontendError(
            f"whether `{ast.unparse(test)}` decides what `{name}` is made of, so it must be "
            "known here",
            e,
        )

    def whole(self, v: Value) -> bool:
        """Whether v is arithmetic on what's known to be ints."""
        return False

    def sized(self, v: Value) -> bool:
        """Whether v is an int that decides a size in a method's annotation."""
        return False

    def decided(self, test: ast.expr, e: ast.AST) -> bool:
        """The caller's choice for a test that decides which class there is."""
        return self.decide(test, "this", e)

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
            if isinstance(e.slice, ast.Slice) and isinstance(
                v, (ast.Tuple, ListParam, ListValue, Modules)
            ):
                return self.eval_slice(v, e)
            if not isinstance(v, (ast.Tuple, ListParam, ListValue, Modules)):
                return at(ast.Subscript(expr_of(v, e), self.index(e.slice), ast.Load()), e)
            i = self.eval(e.slice)
            if isinstance(v, ast.Tuple):
                v = ListValue(list(v.elts))
            if isinstance(v, Modules):
                v = ListValue(v.items)
            if isinstance(v, (ListParam, ListValue)) and isinstance(i, ast.expr):
                n = number_of(i)
                if n is None:
                    self.needs([i])
                elif type(n) is int and n < 0 and isinstance(v, ListValue):
                    if not any(isinstance(x, ast.Starred) for x in v.items):
                        i = at(ast.Constant(n + len(v.items)), e)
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
                return ListValue(items, is_list=not getattr(e, "maybe_tuple", False))
            new = at(ast.Tuple([expr_of(x, e) for x in items], ast.Load()), e)
            new.is_tuple = True  # and not a list that's given for one
            return new
        if isinstance(e, ast.UnaryOp):
            return fold(at(ast.UnaryOp(e.op, self.expr(e.operand)), e))
        if isinstance(e, ast.BinOp):
            left, right = self.eval(e.left), self.eval(e.right)
            lists = (ListValue, ListParam, ast.Tuple)
            if isinstance(e.op, ast.Add) and any(isinstance(v, lists) for v in (left, right)):
                parts = [
                    v.items if isinstance(v, ListValue) else v.elts
                    for v in (left, right)
                    if isinstance(v, (ListValue, ast.Tuple))
                ]
                if len(parts) == 2:
                    items = [*parts[0], *parts[1]]
                    if any(isinstance(v, ast.Tuple) for v in (left, right)):
                        return at(ast.Tuple(items, ast.Load()), e)
                    return ListValue(items)
                self.needs([left, right])
            return fold(at(ast.BinOp(expr_of(left, e), e.op, expr_of(right, e)), e))
        if isinstance(e, ast.BoolOp):
            # the value is one of the operands: the first that decides it, or
            # the last
            stop = isinstance(e.op, ast.Or)
            values: list[ast.expr] = []
            for i, x in enumerate(e.values):
                v = self.eval(x)
                b, is_last = truth(v), i == len(e.values) - 1
                if b is None and not values and not is_last and self.sized(v):
                    b = self.decided(v, e)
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
            body, orelse = self.eval(e.body), self.eval(e.orelse)
            if isinstance(body, ClassValue) or isinstance(orelse, ClassValue):
                return body if self.decided(test, e) else orelse
            if isinstance(body, ast.Tuple) or isinstance(orelse, ast.Tuple):
                # Optional[Tuple[int, int]]: None or a pair, or one of two pairs
                if any(isinstance(v, ast.expr) and is_none(v) for v in (body, orelse)):
                    return body if self.decided(test, e) else orelse
                both = [v.elts if isinstance(v, ast.Tuple) else [] for v in (body, orelse)]
                if len(both[0]) == len(both[1]):
                    items = [at(ast.IfExp(test, a, b), e) for a, b in zip(*both)]
                    return at(ast.Tuple(items, ast.Load()), e)
            return at(ast.IfExp(test, expr_of(body, e), expr_of(orelse, e)), e)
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
        made = self.made(v)
        if made is not None:
            found = self.sp.attribute_of(made, e.attr, v, e)
            if found is not None:
                return found
        if isinstance(v, Space):
            if e.attr not in v.attrs:
                raise FrontendError(f"`{ast.unparse(e)}` isn't assigned yet", e)
            return v.attrs[e.attr]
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

    def made(self, v: Value) -> ast.Call | None:
        """The call that made the module v, if it's known."""
        return v if isinstance(v, ast.Call) else None

    def index(self, i: ast.expr) -> ast.expr:
        """An array's index."""
        if isinstance(i, ast.Tuple):
            return at(ast.Tuple([self.index(x) for x in i.elts], ast.Load()), i)
        if isinstance(i, ast.Slice):
            parts = [None if x is None else self.expr(x) for x in (i.lower, i.upper, i.step)]
            return at(ast.Slice(*parts), i)
        return self.expr(i)

    def eval_slice(self, v: Value, e: ast.Subscript) -> Value:
        """v[a:b:c], of a list or tuple whose items are known."""
        items = v.elts if isinstance(v, ast.Tuple) else getattr(v, "items", None)
        if isinstance(v, ListParam):
            self.needs([v])
        given = [e.slice.lower, e.slice.upper, e.slice.step]
        values = [None if x is None else self.expr(x) for x in given]
        parts = [number_of(x) for x in values]
        known = isinstance(items, list) and not any(isinstance(x, ast.Starred) for x in items)
        if known:
            self.needs([x for x in values if x is not None])
        if not known or any(type(p) is not int for p, x in zip(parts, given) if x is not None):
            raise FrontendError(f"which items `{ast.unparse(e)}` has isn't known here", e)
        part = items[slice(*parts)]
        if isinstance(v, ast.Tuple):
            return at(ast.Tuple(part, ast.Load()), e)
        return ListValue(part, v.is_list) if isinstance(v, ListValue) else type(v)(part)

    def eval_compare(self, e: ast.Compare) -> Value:
        values = [self.eval(x) for x in [e.left, *e.comparators]]
        if len(e.ops) == 1 and isinstance(e.ops[0], (ast.In, ast.NotIn)):
            x, xs = values
            items = xs.elts if isinstance(xs, (ast.Tuple, ast.List)) else None
            items = xs.items if isinstance(xs, ListValue) else items
            if items is not None and all(isinstance(v, ast.Constant) for v in [x, *items]):
                found = any(x.value == v.value for v in items)
                return boolean(found == isinstance(e.ops[0], ast.In), e)
            self.needs([x, *(items or [xs])])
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
        if isinstance(e, (ast.Constant, ast.BinOp, ast.UnaryOp, ast.Compare, ast.Tuple)):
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
        over = self.eval(gen.iter)
        if isinstance(over, ast.Call) and self.sp.t.qualname(over.func) == "torch.linspace":
            over = self.spaced(over)
        items = over.elts if isinstance(over, ast.Tuple) else None
        items = over.items if isinstance(over, ListValue) else items
        if items is not None and not gen.ifs:
            if not any(isinstance(x, ast.Starred) for x in items):
                # what it's over is written out, and so is what it makes
                out = []
                for x in items:
                    self.env[gen.target.id] = x
                    out.append(self.eval(e.elt))
                self.env = saved
                return ListValue(out, isinstance(e, ast.ListComp))
        self.free(gen.target.id, e)
        try:
            over = self.eval(gen.iter)
            elt = self.expr(e.elt)
            ifs = [self.expr(x) for x in gen.ifs]
        except Irregular as err:
            self.env = dict(saved)
            self.needs([over])
            bounds = [number_of(x) for x in over.args] if isinstance(over, ast.Call) else [None]
            if all(type(b) is int for b in bounds) and not gen.ifs:
                if ast.unparse(over.func) == "range" and len(range(*bounds)) <= MAX_UNROLLED:
                    out = []
                    for i in range(*bounds):
                        self.env[gen.target.id] = at(ast.Constant(i), e)
                        out.append(self.eval(e.elt))
                    return ListValue(out, isinstance(e, ast.ListComp))
            raise FrontendError(f"`{ast.unparse(e)}` isn't supported: {err}", e) from None
        finally:
            self.env = saved
        new = ast.comprehension(gen.target, expr_of(over, e), ifs, 0)
        comp = at(ast.ListComp(elt, [new]), e)
        # a list like any other, whose items are built alike
        if isinstance(over, ast.Call) and not ifs:
            return ListValue([at(ast.Starred(comp, ast.Load()), e)])
        return comp

    def spaced(self, e: ast.Call) -> Value:
        """The numbers in torch.linspace(a, b, n), which decide what's made if
        they're a module's rate, say. They're close to what torch gives: exactly
        that at both ends, and so on the same side of 0."""
        if e.keywords or len(e.args) != 3:
            return e
        a, b, n = (number_of(x) for x in e.args)
        if None in (a, b, n) or type(n) is not int or not 0 <= n <= MAX_LISTED:
            self.needs(e.args)
            return e
        step = (b - a) / max(n - 1, 1)
        xs = [a + i * step if 2 * i < n else b - (n - 1 - i) * step for i in range(n)]
        xs = [struct.unpack("f", struct.pack("f", x))[0] for x in xs]
        if any(x < 0 for x in xs):
            return e
        return ListValue([at(ast.Constant(x), e) for x in xs])

    def free(self, name: str, e: ast.AST) -> None:
        """Let name stand for itself, as a loop's variable."""
        self.env.pop(name, None)
        self.loose.add(name)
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
        whole = self.sp.class_value(e)
        if whole is not None:
            return whole  # a partial
        f = self.eval(e.func)
        if isinstance(f, MethodValue):
            return self.method(e, f.fn)
        if isinstance(f, ClassValue):
            f, e = f.call(e)
        if isinstance(f, ClassValue) and f.name in self.sp.generics:
            g = self.sp.generics[f.name]
            env = self.sp.arguments(g, e, self.eval)
            return self.sp.construct(g, e, env, self)
        if isinstance(e.func, ast.Name) and e.func.id not in self.env and len(e.args) == 1:
            if e.func.id == "len":
                v = self.eval(e.args[0])
                if isinstance(v, ast.Tuple):
                    v = ListValue(list(v.elts))
                if isinstance(v, (ListValue, ListParam, Modules)):
                    return self.length(v, e)
            if e.func.id in ("list", "tuple") and not e.keywords:
                v = self.eval(e.args[0])
                if isinstance(v, ast.Tuple):
                    v = ListValue(list(v.elts))
                if e.func.id == "tuple" and isinstance(v, ListValue):
                    if all(isinstance(x, ast.Constant) for x in v.items):
                        return at(ast.Tuple(list(v.items), ast.Load()), e)
                if isinstance(v, (ListValue, ListParam)):
                    return ListValue(list(v.items)) if isinstance(v, ListValue) else v
        found = self.builtin(e)
        if found is not None:
            return found
        if not e.keywords:
            q = self.sp.t.qualname(e.func)
            if q == MODULE and not e.args:
                return Space({})
            if q == MODULE_LIST and len(e.args) <= 1:
                v = self.eval(e.args[0]) if e.args else ListValue([])
                if isinstance(v, ListValue):
                    return Modules(list(v.items))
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

    def builtin(self, e: ast.Call) -> Value | None:
        """min, max or sum of a tuple or list, isinstance(x, list), int(n), or
        an item() that's known. None for another call."""
        f = e.func
        if isinstance(f, ast.Attribute) and f.attr == "item" and not e.args:
            x = self.eval(f.value)
            return x if number_of(x) is not None else None
        if not isinstance(f, ast.Name) or f.id in self.env or e.keywords:
            return None
        if f.id == "isinstance" and len(e.args) == 2:
            v, kinds = self.eval(e.args[0]), e.args[1]
            kinds = kinds.elts if isinstance(kinds, ast.Tuple) else [kinds]
            if all(isinstance(k, ast.Name) and k.id in TYPES for k in kinds):
                if isinstance(v, (ListValue, ListParam, ast.Tuple)):
                    either = {"list", "tuple"} & {k.id for k in kinds}
                    if len(either) == 1:
                        self.needs([v])
                        if getattr(v, "is_list", False):
                            return boolean("list" in either, e)
                        if getattr(v, "is_tuple", False):
                            return boolean("tuple" in either, e)
                        raise FrontendError(
                            f"whether `{ast.unparse(e.args[0])}` is a list or a tuple isn't known",
                            e,
                        )
                    return boolean(bool(either), e)
                if number_of(v) is not None or isinstance(v, ast.Constant):
                    x = v.value if isinstance(v, ast.Constant) else number_of(v)
                    return boolean(isinstance(x, tuple(TYPES[k.id] for k in kinds)), e)
                self.needs([v])
            return None
        if f.id == "int" and len(e.args) == 1:
            x = self.eval(e.args[0])
            n = number_of(x)
            if type(n) is int or self.whole(x):
                return x
            if n is not None and n >= 0:
                return at(ast.Constant(int(n)), e)
            return None
        if f.id not in ("min", "max", "sum") or not e.args or f.id == "sum" and len(e.args) > 1:
            return None
        values = [self.eval(x) for x in e.args]
        if len(values) == 1:
            if isinstance(values[0], ListParam):
                self.needs(values)
            v = values[0]
            values = v.elts if isinstance(v, ast.Tuple) else getattr(v, "items", None)
            if not isinstance(values, list) or any(isinstance(x, ast.Starred) for x in values):
                return None
        numbers = [number_of(x) for x in values]
        if None not in numbers and (numbers or f.id == "sum"):
            n = {"min": min, "max": max, "sum": sum}[f.id](numbers)
            return at(ast.Constant(n), e) if n >= 0 else None
        if len(e.args) > 1 or not values or not all(is_int(x) for x in values):
            return None
        out = values[0]
        for x in values[1:]:
            pair = ast.BinOp(out, ast.Add(), x) if f.id == "sum" else ast.Call(f, [out, x], [])
            out = fold(at(pair, e))
        return out

    def length(self, v: ListValue | ListParam, e: ast.AST) -> Value:
        if isinstance(v, (ListValue, Modules)):
            if not any(isinstance(x, ast.Starred) for x in v.items):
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

    def __init__(
        self, sp: Specialiser, g: Generic, choices: dict[str, str], fixed: dict[str, Value]
    ):
        super().__init__(sp)
        self.g, self.choices = g, choices
        self.fixed = {n: v for n, v in fixed.items() if v is not SYMBOLIC}
        self.symbolic = fixed.keys() - self.fixed.keys()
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

    def needs(self, values: list[Any]) -> None:
        free = self.loose - self.env.keys()
        if any(isinstance(n, ast.Name) and n.id in free for v in values for n in walk(v)):
            raise Irregular("what this loop makes depends on which iteration it is")
        params = {p.arg.arg: p for p in self.g.params}
        names = [v.name for v in values if isinstance(v, ListParam)]
        for v in values:
            for n in walk(v):
                if isinstance(n, ast.Name):
                    name = n.id[4:-1] if n.id.startswith("len(") else n.id.partition("[")[0]
                    if name in params and not self.flag(n.id):
                        names.append(name)
        names = [n for n in dict.fromkeys(names) if n not in self.fixed]
        if names and not self.symbolic.issuperset(names):
            raise NeedValue(names)

    def floats(self) -> set[str]:
        """The floats that __init__ is given."""
        return {
            p.arg.arg
            for p in self.g.params
            if p.kind == "plain" and not p.optional and last_name(p.arg.annotation) == "float"
        }

    def ints(self) -> set[str]:
        """The ints that __init__ is given."""
        out = {
            p.arg.arg
            for p in self.g.params
            if p.kind == "plain"
            and p.arg.annotation is not None
            # an Optional one is an int too, once that it isn't None is known
            and (not p.optional or self.choices.get(p.arg.arg) == GIVEN)
            and last_name(optional_inner(p.arg.annotation) or p.arg.annotation) == "int"
        }
        lists = [p.arg.arg for p in self.g.params if p.kind == "ints"]
        return out | {f"{n}[{i}]" for n in lists for i in range(self.lengths.get(n, (0,))[0])}

    def known(self) -> dict[str, bool]:
        return {k: o == "True" for k, o in self.choices.items() if k in self.g.tests}

    def test(self, e: ast.expr) -> bool | ast.expr:
        t = super().test(e)
        found = None if isinstance(t, bool) else self.condition(t)
        if found is not None:
            value = conditions.implied(found[0], self.known())
            if value is not None:
                return value == found[2]
        return t

    def condition(self, test: ast.expr) -> tuple[str, ast.expr, bool] | None:
        return conditions.of_test(test, self.ints(), self.floats())

    def decide(self, test: ast.expr, name: str, e: ast.AST) -> bool:
        inner = next((n for n in ast.walk(test) if isinstance(n, ast.IfExp)), None)
        if inner is not None and self.condition(inner.test) is not None:
            # (0 if small else shift) > 0
            chosen = inner.body if self.decide(inner.test, name, e) else inner.orelse
            test = replace_node(test, inner, chosen)
            holds = truth(test)
            return self.decide(test, name, e) if holds is None else holds
        found = self.condition(test)
        if found is None:
            return super().decide(test, name, e)
        key, base, holds = found
        value = conditions.implied(key, self.known())
        if value is None:
            if any(not (isinstance(v, ClassValue) or is_none(v)) for v in self.fixed.values()):
                # it's run for what callers give already: if they know this
                # too, there are fewer cases
                names = {n.id.partition("[")[0] for n in ast.walk(base) if isinstance(n, ast.Name)}
                names = {p.arg.arg for p in self.g.params} & names - self.fixed.keys()
                if names - self.symbolic:
                    raise NeedValue(sorted(names - self.symbolic), soft=True)
            self.g.tests[key] = base
            value = self.choose(key, ["True", "False"]) == "True"
        return value == holds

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
            if p.length is not None:
                self.lengths[n] = (p.length, True)
                items = [ast.Name(f"{n}[{i}]", ast.Load()) for i in range(p.length)]
                name = at(ast.Tuple([at(x, p.arg) for x in items], ast.Load()), p.arg)
            name = self.fixed.get(n, name)
            ann = optional_inner(p.arg.annotation) or p.arg.annotation if p.arg.annotation else None
            if isinstance(name, ListValue) and isinstance(ann, ast.Subscript):
                if last_name(ann.value) in ("tuple", "Tuple"):
                    # it can't change, so it can have several names
                    name = at(ast.Tuple(list(name.items), ast.Load()), p.arg)
            self.env[n] = name
        for p in self.g.params:
            if p.arg.arg in self.g.sizes and p.arg.arg not in self.fixed:
                self.choose(p.arg.arg, [NONE_OPTION, GIVEN] if p.optional else ["True", "False"])
        try:
            self.block(self.g.init.body)
        except Raises as r:
            return Leaf(raises=r)
        finally:
            self.g.inlined |= self.inlined
        known = self.known()
        asserts = [
            at(ast.Assert(t if known[k] else at(ast.UnaryOp(ast.Not(), t), t), None), t)
            for k, t in self.g.tests.items()
            if k in known
        ]
        statics: dict[str, Any] = {}
        body = asserts + self.body(statics)
        leaf = Leaf(lengths=self.lengths, conditions=known)
        leaf.body, leaf.statics, leaf.fixed = body, statics, self.fixed
        used = {n.id for s in leaf.body for n in ast.walk(s) if isinstance(n, ast.Name)}
        top = Outside(self.sp, set())
        for p in self.g.params:
            n = p.arg.arg
            if n in self.fixed or (n in self.choices and self.choices[n] != GIVEN):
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
            isinstance(v, (ListParam, FunctionParam))
            or (isinstance(v, ast.Name) and v.id == name)
            or (p.length is not None and p.optional and name not in self.fixed)
        ):
            return v
        if p.kind == "class" and not p.options:
            raise NeedValue([name])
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
            if isinstance(v, (Modules, Space)):
                return v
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

    def made(self, v: Value) -> ast.Call | None:
        if isinstance(v, ast.Attribute) and isinstance(v.value, ast.Name):
            if v.value.id == self.g.self_name:
                v = self.attributes.get(v.attr)
        return super().made(v)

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

    def body(self, statics: dict[str, Any]) -> list[ast.stmt]:
        """The statements that remain: an attribute is assigned the last value
        it was given. A module made for nothing is still made. statics is
        filled with what methods may use (see Leaf)."""
        names: dict[int, str] = {}  # each module's attribute

        def flat(path: str, v: Any, s: ast.stmt) -> Any:
            """Assign the modules in v to attributes called after where they
            are, like down[0].block[1], and give what's where."""
            if isinstance(v, Modules) and not any(isinstance(x, ast.Starred) for x in v.items):
                return Modules([flat(f"{path}[{i}]", x, s) for i, x in enumerate(v.items)])
            if isinstance(v, Space):
                return Space({k: flat(f"{path}.{k}", x, s) for k, x in v.attrs.items()})
            if isinstance(v, Modules):
                func = at(ast.Name("(ModuleList)", ast.Load()), s)
                x = v.items[0].value if len(v.items) == 1 else at(ast.List(v.items, ast.Load()), s)
                v = at(ast.Call(func, [x], []), s)
            if not isinstance(v, ast.expr):
                raise FrontendError(f"`self.{path}` isn't a module", s)
            if id(v) not in names:
                names[id(v)] = path
                target = ast.Attribute(at(ast.Name(self.g.self_name, ast.Load()), s), path)
                target.ctx = ast.Store()
                where = v if isinstance(v, ast.Call) else s
                out.append(at(ast.Assign([at(target, s)], v), where))
            return ast.Attribute(ast.Name(self.g.self_name, ast.Load()), names[id(v)], ast.Load())

        def ints(path: str, v: ListValue, s: ast.stmt) -> ListValue:
            """Assign a tuple's ints to attributes called size[0] and so on."""
            items = []
            for i, x in enumerate(v.items):
                me = at(ast.Name(self.g.self_name, ast.Load()), s)
                target = at(ast.Attribute(me, f"{path}[{i}]", ast.Store()), s)
                out.append(at(ast.Assign([target], x), s))
                items.append(x if number_of(x) is not None else load(target))
            return ListValue(items)

        def emit(entries: list[tuple[str | None, Any, ast.stmt]]) -> None:
            nonlocal out
            last = {attr: i for i, (attr, _, _) in enumerate(entries) if attr is not None}
            used: set[int] = set()
            for i, (attr, x, _) in enumerate(entries):
                if attr is None and isinstance(x, (ast.stmt, Kept)) or last.get(attr) == i:
                    used |= {id(n) for n in walk(x) if n is not x or attr is not None}
            for i, (attr, x, s) in enumerate(entries):
                if isinstance(x, Kept):
                    outer, bodies = out, []
                    for branch in (x.body, x.orelse):
                        out = []
                        emit(branch)
                        bodies.append(out)
                    out = outer
                    if any(bodies):
                        body = bodies[0] or [at(ast.Pass(), s)]
                        out.append(at(ast.If(x.test, body, bodies[1]), s))
                    continue
                if attr is None and isinstance(x, ast.stmt):
                    out.append(x)
                    continue
                if attr is not None and last[attr] == i and isinstance(x, (Modules, Space)):
                    statics[attr] = flat(attr, x, s)
                    continue
                if attr is not None and isinstance(x, ListValue):
                    if last[attr] == i:
                        statics[attr] = ints(attr, x, s)
                    continue
                if attr is None or last[attr] != i:
                    if not isinstance(x, ast.Call) or id(x) in used:
                        continue
                    attr = f"(made on line {s.lineno})"
                me = at(ast.Name(self.g.self_name, ast.Load()), s)
                target = at(ast.Attribute(me, attr, ast.Store()), s)
                out.append(at(ast.Assign([target], x), s))

        out: list[ast.stmt] = []
        emit(self.out)
        for attr, v in self.attributes.items():
            if isinstance(v, ast.Tuple):
                v = ListValue(list(v.elts))
            if attr in statics:
                continue
            if isinstance(v, ast.Constant) or (
                isinstance(v, ListValue) and all(isinstance(x, ast.Constant) for x in v.items)
            ):
                statics[attr] = v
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
            targets = s.targets if isinstance(s, ast.Assign) else [s.target]
            if isinstance(targets[0], ast.Tuple) and isinstance(s.value, ast.Tuple):
                if any(isinstance(x, ast.List) for x in s.value.elts):
                    # last, layers = d, []: a list that's made here
                    values = [self.eval(x) for x in s.value.elts]
                    lists = [x for x, v in zip(s.value.elts, values) if isinstance(v, ListValue)]
                    if all(isinstance(x, ast.List) for x in lists):
                        self.assign(targets[0], ListValue(values), s)
                        return None
            value = self.eval(s.value)
            if isinstance(value, ListValue) and not isinstance(s.value, (ast.List, ast.ListComp)):
                copied = isinstance(s.value, (ast.BinOp, ast.Subscript, ast.Call))
                if not (copied and self.method_of(s.value) is None) and not (
                    self.unchanged(s.value) and all(self.unchanged(t) for t in targets)
                ):
                    raise FrontendError(
                        f"`{first_line(s)}` gives a list a second name, which would change with it",
                        s,
                    )
            self.assign(s.targets[0] if isinstance(s, ast.Assign) else s.target, value, s)
            return None
        if isinstance(s, ast.AugAssign):
            old = self.eval(load(s.target))
            if isinstance(old, ast.Subscript):
                # x[:, 0] += 1, of an array: its shape stays what it is
                x = self.written(old, s.target)
                self.out.append((None, at(ast.AugAssign(x, s.op, self.expr(s.value)), s), s))
                return None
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
            f = s.value.func
            if isinstance(f, ast.Name) and f.id == "print" and f.id not in self.env:
                return None
            if isinstance(f, ast.Attribute) and f.attr in ("append", "insert", "extend"):
                xs = self.eval(f.value)
                if isinstance(xs, Modules) and not s.value.keywords:
                    self.grow(xs, f.attr, [self.eval(x) for x in s.value.args], s)
                    return None
            v = self.eval(s.value)
            if isinstance(v, ast.expr) and is_none(v):
                return None
            self.out.append((None, at(ast.Expr(expr_of(v, s)), s), s))
            return None
        raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)

    def grow(self, xs: Modules, how: str, args: list[Any], s: ast.stmt) -> None:
        """xs.append(x), xs.insert(i, x) or xs.extend(ys)."""
        known = not any(isinstance(x, ast.Starred) for x in xs.items)
        if how == "append" and len(args) == 1:
            xs.items.append(args[0])
        elif how == "extend" and len(args) == 1 and isinstance(args[0], (Modules, ListValue)):
            xs.items += args[0].items
        elif how == "insert" and len(args) == 2 and known and type(number_of(args[0])) is int:
            xs.items.insert(number_of(args[0]), args[1])
        else:
            raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)

    def method_of(self, e: ast.expr) -> MethodValue | None:
        """The method that e calls, if it's run here."""
        f = self.eval(e.func) if isinstance(e, ast.Call) else None
        return f if isinstance(f, MethodValue) else None

    def unchanged(self, x: ast.expr) -> bool:
        """Whether nothing in the class changes the list called x in place."""
        if not isinstance(x, (ast.Name, ast.Attribute)) or self.calls:
            return False
        if isinstance(x, ast.Attribute) and self.g.node.name in self.sp.names:
            return False
        name = x.id if isinstance(x, ast.Name) else x.attr

        def named(n: ast.AST) -> bool:
            return (isinstance(n, ast.Name) and n.id == name) or (
                isinstance(n, ast.Attribute) and n.attr == name
            )

        for n in ast.walk(self.sp.tree):
            if isinstance(n, ast.Attribute) and n.attr in CHANGING and named(n.value):
                return False
            if isinstance(n, ast.Subscript) and not isinstance(n.ctx, ast.Load) and named(n.value):
                return False
            if isinstance(n, ast.AugAssign) and named(n.target):
                return False
        return True

    def own_list(self, name: str, s: ast.stmt) -> None:
        """An error if a list to change is one that a method was passed."""
        if name in self.borrowed:
            raise FrontendError(f"`{name}` is the caller's list, so it can't be changed here", s)

    def written(self, x: ast.Subscript, e: ast.expr) -> ast.expr:
        """x[i], to assign to, where x is an array that's a local again."""
        name = ast.unparse(e.value)
        local = at(ast.Name(f"({name} on line {e.lineno})", ast.Store()), e)
        self.out.append((None, at(ast.Assign([local], x.value), e), e))
        return at(ast.Subscript(load(local), x.slice, ast.Store()), e)

    def assign(self, target: ast.expr, value: Value, s: ast.stmt) -> None:
        if isinstance(target, ast.Name):
            self.env[target.id] = value
            self.borrowed.discard(target.id)
            if isinstance(value, ast.Call) and not is_plain(value):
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
            if isinstance(value, ast.Tuple) or (isinstance(value, ListValue) and value.items):
                items = value.elts if isinstance(value, ast.Tuple) else value.items
                if all(is_int(x) for x in items):
                    value = ListValue(list(items))
                    self.out.append((target.attr, value, s))
                    return
            if isinstance(value, (ast.expr, Modules, Space)):
                self.out.append((target.attr, value, s))
            return
        if isinstance(target, ast.Attribute):
            base = self.eval(target.value)
            if isinstance(base, Space):
                base.attrs[target.attr] = value
                return
        if isinstance(target, ast.Subscript):
            old = self.eval(load(target))
            if isinstance(old, ast.Subscript):
                x = self.written(old, target)
                self.out.append((None, at(ast.Assign([x], expr_of(value, s)), s), s))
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
            if self.residual(s, test):
                return None
            test = self.structural(test, s)
        return self.block(s.body if test else s.orelse)

    def residual(self, s: ast.If, test: ast.expr) -> bool:
        """Keep an `if` on ints that only decides which attributes there are,
        or what ints are, for the translator, which checks each case. False,
        having done nothing, if it decides more than that."""
        if self.condition(test) is None:
            return False
        before = self.snapshot()
        calls = list(self.calls)
        ends = []
        for stmts in (s.body, s.orelse):
            mark = len(self.out)
            try:
                if self.block(stmts) is not None:
                    self.restore(before)
                    return False
                stop = None
            except Raises as r:
                stop = r
            except Irregular:
                self.restore(before)
                raise
            self.calls = calls
            ends.append((stop, *self.snapshot(), mark))
            self.restore(before)
        (stop1, env1, attrs1, out1, lengths1, mark), (stop2, env2, attrs2, out2, lengths2, _) = ends
        if stop1 is not None and stop2 is not None:
            raise stop1
        if stop1 is not None or stop2 is not None:
            # what follows only runs in the other case
            stop = stop1 or stop2
            fails = test if stop1 is not None else fold(at(ast.UnaryOp(ast.Not(), test), test))
            why = stop.stmt if isinstance(stop.stmt, ast.Raise) else at(ast.Raise(None, None), s)
            self.restore(
                (env2, attrs2, out2, lengths2) if stop1 else (env1, attrs1, out1, lengths1)
            )
            self.out.insert(mark, (None, at(ast.If(fails, [why], []), s), s))
            return True
        merged = []
        for old, a, b in ((before[0], env1, env2), (before[1], attrs1, attrs2)):
            new = {}
            for n in [*a, *(n for n in b if n not in a)]:
                if n in a and n in b and dump(a[n]) == dump(b[n]):
                    new[n] = a[n]
                    continue
                pair = [a.get(n), b.get(n)]
                if all(is_int(v) for v in pair):
                    new[n] = at(ast.IfExp(test, *pair), s)
                elif (
                    old is before[1]
                    and n not in old
                    and all(
                        v is None or is_attribute(v) or isinstance(v, (Modules, Space))
                        for v in pair
                    )
                ):
                    if any(isinstance(v, (Modules, Space)) for v in pair) and None not in pair:
                        return False  # another structure in each case
                    new[n] = pair[0] if isinstance(pair[0], ast.Call) else pair[1] or pair[0]
                elif old is before[0] and n not in old and None in pair:
                    continue  # bound in one branch only
                else:
                    return False
            merged.append(new)
        if lengths1 != lengths2:
            return False
        added = out1[mark:], out2[mark:]
        for attr, x, _ in (*added[0], *added[1]):
            if attr in before[1] or not isinstance(x, (ast.AST, Modules, Space, Kept)):
                return False
        self.env, self.attributes = merged
        if any(added):
            self.out.append((None, Kept(test, *added), s))
        return True

    def whole(self, v: Value) -> bool:
        return is_int(v) and all(
            n.id in self.ints() or n.id in ("min", "max")
            if isinstance(n, ast.Name)
            else type(n.value) is int
            for n in ast.walk(v)
            if isinstance(n, (ast.Name, ast.Constant))
        )

    def sized(self, v: Value) -> bool:
        return isinstance(v, ast.Name) and v.id in self.g.sizes and v.id in self.ints()

    def decided(self, test: ast.expr, e: ast.AST) -> bool:
        for n in ast.walk(test):
            if isinstance(n, ast.Name) and self.flag(n.id) and n.id not in self.choices:
                self.choose(n.id, ["True", "False"])
        return self.structural(test, e)

    def structural(self, test: ast.expr, s: ast.If) -> bool:
        """Whether a test of ints holds, which decides what __init__ makes."""
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            return not self.structural(test.operand, s)
        if isinstance(test, ast.Constant):
            return bool(test.value)
        if isinstance(test, ast.Name) and test.id in self.choices:
            return self.choices[test.id] == "True"
        if isinstance(test, ast.BoolOp):
            stop = isinstance(test.op, ast.Or)
            return stop if any(self.structural(v, s) == stop for v in test.values) else not stop
        if self.condition(test) is None and not any(
            isinstance(n, ast.IfExp) for n in ast.walk(test)
        ):
            self.needs([test])
            raise FrontendError(
                f"`if {ast.unparse(s.test)}:` depends on the values of ints, so what "
                "`__init__` makes isn't known",
                s,
            )
        return self.decide(test, self.g.node.name, s)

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
        if s.orelse:
            raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)
        items = self.paired(s.iter)
        if items is not None:
            for v in items:
                self.iteration(s, v)
            return
        if not isinstance(s.target, ast.Name) and not isinstance(s.iter, (ast.List, ast.Tuple)):
            raise FrontendError(f"`{first_line(s)}` isn't supported in this `__init__` yet", s)
        backwards = (
            isinstance(s.iter, ast.Call)
            and isinstance(s.iter.func, ast.Name)
            and s.iter.func.id == "reversed"
            and len(s.iter.args) == 1
        )
        over = self.eval(s.iter.args[0] if backwards else s.iter)
        if isinstance(over, ListParam):
            self.needs([over])
        if isinstance(over, ast.Tuple):
            over = ListValue(list(over.elts))
        if backwards and isinstance(over, ListValue):
            over = ListValue(over.items[::-1])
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
            if backwards:
                raise Irregular("a loop over `reversed(...)` needs bounds that are known")
            self.repeated(s, over)
        except Irregular as err:
            bounds = [x.value if isinstance(x, ast.Constant) else None for x in over.args]
            if None in bounds:
                self.restore(before)
                self.needs(over.args)
            if None in bounds or len(range(*bounds)) > MAX_UNROLLED:
                raise FrontendError(str(err), s) from None
            self.restore(before)
            for i in reversed(range(*bounds)) if backwards else range(*bounds):
                self.iteration(s, at(ast.Constant(i), s))

    def iteration(self, s: ast.For, value: Value) -> None:
        self.assign(s.target, value, s)
        if self.block(s.body) is not None:
            raise FrontendError("`return` inside a loop isn't supported", s)

    def snapshot(self):
        saved = dict(self.env), dict(self.attributes), list(self.out), dict(self.lengths)
        return self.copied(saved)

    def copied(self, saved):
        """saved, with copies of the module lists in it, which are changed in
        place. What's in several places still is."""
        values = [*saved[0].values(), *saved[1].values()]
        return (
            copy.deepcopy(saved) if any(isinstance(v, (Modules, Space)) for v in values) else saved
        )

    def restore(self, saved) -> None:
        env, attributes, out, lengths = self.copied(saved)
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
            if (
                isinstance(old, Modules)
                and isinstance(v, Modules)
                and len(v.items) > len(old.items)
            ):
                raise Irregular(f"the loop changes `{n}`, an nn.ModuleList that isn't `self`'s")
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
        needs = [x for _, x, _ in first[2][n_out:] if is_need(x)]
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


def load(t: ast.expr) -> ast.expr:
    """A target, as the value it has."""
    t = copy.copy(t)
    t.ctx = ast.Load()
    return t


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
    if isinstance(v, (ListValue, Modules)):
        return "[" + ", ".join(dump(x) for x in v.items) + "]"
    if isinstance(v, Kept):
        return repr((dump(v.test), *([(a, dump(x)) for a, x, _ in b] for b in (v.body, v.orelse))))
    if isinstance(v, Space):
        return repr({k: dump(x) for k, x in v.attrs.items()})
    return repr(v)


def show(v: Value) -> str:
    """A constant, or a list or tuple of them, without spaces. __init__ is only
    run once for those that are shown alike."""
    if isinstance(v, ListValue):
        items = ",".join(show(x) for x in v.items)
        return f"[{items}]" if v.is_list else f"({items})"
    if isinstance(v, ClassValue):
        return v.name
    return re.sub(r"\s+", "", ast.unparse(v))


def expr_of(v: Any, e: ast.AST) -> ast.expr:
    """A value as an expression."""
    if isinstance(v, ast.expr):
        return v
    if isinstance(v, ClassValue):
        return v.expr
    if isinstance(v, ListValue):
        items = at(ast.List([expr_of(x, e) for x in v.items], ast.Load()), e)
        items.maybe_tuple = not v.is_list
        return items
    if isinstance(v, FunctionParam):
        return at(ast.Name(v.name, ast.Load()), e)
    if isinstance(v, ListParam):
        raise FrontendError(f"`{v.name}` is a list, which can only be indexed here", e)
    raise FrontendError(f"`{v.fn.name}` is a method; call it", e)


def walk(v: Any):
    if isinstance(v, Kept):
        return [n for b in (v.body, v.orelse) for _, x, _ in b for n in walk(x)]
    if isinstance(v, (Modules, ListValue)):
        return [n for x in v.items for n in walk(x)]
    if isinstance(v, Space):
        return [n for x in v.attrs.values() for n in walk(x)]
    return ast.walk(v) if isinstance(v, ast.AST) else ()


def is_int(v: Any) -> bool:
    """Whether a value is arithmetic on ints, or a number."""
    allowed = (ast.Name, ast.Constant, ast.BinOp, ast.IfExp, ast.Compare)
    if isinstance(v, ast.Call) and is_plain(v) and v.func.id in ("min", "max"):
        return all(is_int(x) for x in v.args)
    if not isinstance(v, allowed) or is_none(v):
        return False
    return all(is_int(n) for n in ast.iter_child_nodes(v) if isinstance(n, ast.expr))


def is_plain(e: ast.Call) -> bool:
    """Whether a call only computes an int or a slice, whose value is used
    where it's needed."""
    return isinstance(e.func, ast.Name) and e.func.id in ("slice", "min", "max", "int")


def is_attribute(v: Any) -> bool:
    """Whether a value can be what an attribute has in one case: a module that
    was made, None or a number."""
    return isinstance(v, ast.Call) or is_int(v) or (isinstance(v, ast.expr) and is_none(v))


def number_of(e: Any) -> int | float | None:
    """number, or minus one."""
    if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.USub):
        n = number(e.operand)
        return None if n is None else -n
    return number(e) if isinstance(e, ast.expr) else None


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


TYPES = {"list": list, "tuple": tuple, "int": int, "float": float, "bool": bool, "str": str}
ARITHMETIC = {
    ast.Add: lambda a, b: a + b,
    ast.Sub: lambda a, b: a - b,
    ast.Mult: lambda a, b: a * b,
    ast.FloorDiv: lambda a, b: a // b,
    ast.Mod: lambda a, b: a % b,
    ast.Pow: lambda a, b: a**b,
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
    if isinstance(e, ast.Call) and is_plain(e) and e.func.id in ("min", "max") and not e.keywords:
        ns = [number_of(x) for x in e.args]
        if len(ns) > 1 and None not in ns:
            return at(ast.Constant((min if e.func.id == "min" else max)(ns)), e)
    if isinstance(e, ast.BinOp) and type(e.op) in ARITHMETIC:
        a, b = number(e.left), number(e.right)
        if isinstance(a, int) and isinstance(b, int):
            if b == 0 and isinstance(e.op, (ast.FloorDiv, ast.Mod)):
                return e
            if isinstance(e.op, ast.Pow) and not 0 <= b <= 64:
                return e
            n = ARITHMETIC[type(e.op)](int(a), int(b))
            return at(ast.Constant(n), e) if n >= 0 else e
        if isinstance(e.op, ast.FloorDiv) and type(b) is int and b == 1 and is_int(e.left):
            return e.left
        # n * 1 is n, for the ints that this has
        if isinstance(e.op, ast.Mult) and type(b) is int and b == 1:
            return e.left
        if isinstance(e.op, ast.Mult) and type(a) is int and a == 1:
            return e.right
        return e
    if isinstance(e, ast.Compare) and len(e.ops) == 1 and isinstance(e.ops[0], (ast.Is, ast.IsNot)):
        both = [e.left, e.comparators[0]]
        if all(isinstance(x, ast.Constant) for x in both) and any(is_none(x) for x in both):
            return boolean(all(is_none(x) for x in both) == isinstance(e.ops[0], ast.Is), e)
    if isinstance(e, ast.Compare) and len(e.ops) > 1:
        parts = [e.left, *e.comparators]
        if all(number_of(x) is not None for x in parts) and all(type(o) in COMPARE for o in e.ops):
            xs = [number_of(x) for x in parts]
            holds = all(COMPARE[type(o)](a, b) for o, a, b in zip(e.ops, xs, xs[1:]))
            return boolean(holds, e)
    if isinstance(e, ast.Compare) and len(e.ops) == 1 and type(e.ops[0]) in COMPARE:
        a, b = number(e.left), number(e.comparators[0])
        both = [e.left, e.comparators[0]]
        if all(isinstance(x, ast.Constant) and isinstance(x.value, str) for x in both):
            a, b = both[0].value, both[1].value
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


def is_need(s: Any) -> bool:
    """Whether a statement that's left only says what __init__ needs."""
    return isinstance(s, ast.Assert) or (isinstance(s, ast.If) and only_raises(s))


def only_raises(s: ast.If) -> bool:
    return not s.orelse and len(s.body) == 1 and isinstance(s.body[0], ast.Raise)


def replace_node(e: ast.expr, old: ast.AST, new: ast.expr) -> ast.expr:
    """e with new in place of old, folded."""
    if e is old:
        return new
    e = copy.copy(e)
    for k, v in ast.iter_fields(e):
        if isinstance(v, ast.expr):
            setattr(e, k, replace_node(v, old, new))
        elif isinstance(v, list):
            setattr(e, k, [replace_node(x, old, new) if isinstance(x, ast.expr) else x for x in v])
    return fold(e)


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
