import Confirm.Sigs

/-!
# From the IR to the calculus

A function's body becomes a command, whose locals are numbered and whose calls
have locals as arguments. What a class's constructor guarantees about its ints
becomes an assert, in its methods and where they're called: that's the assumption
that every instance was built by its constructor. This is trusted.
-/

namespace Confirm
open ShapeCalculus

/-- Picks one of a function's signatures: an overload, at types for its arguments. -/
structure Key where
  over : Nat := 0
  args : List Ty := []

inductive Callee
  /-- A declared function. If its body is checked, it has the one signature `one`. -/
  | decl (name : String) (sigs : List Decl) (extra invariant : List Constr) (one : Option Sig)
  | prim (p : PrimF)
deriving Inhabited

def Callee.at : Callee → Key → Except String Sig
  | .decl _ _ _ _ (some s), _ => return s
  | .decl _ sigs extra _ none, k =>
    match sigs[k.over]? with
    | some d => d.at extra k.args
    | none => throw "no such overload"
  | .prim p, k => p.at k.args

def inst (fs : Array Callee) (f : Nat) (k : Key) : Option Sig :=
  fs[f]?.bind fun c => (c.at k).toOption

structure ES where
  /-- the locals with names, by number -/
  names : List String := []
  temps : Nat := 0
  funs : Array Callee
  /-- what the enclosing loop carries -/
  carried : List (String × String) := []

abbrev E := StateT ES (Except String)

def firstTemp : Nat := 1000

def loc (x : String) : E Nat := do
  let s ← get
  match s.names.idxOf? x with
  | some i => return i
  | none =>
    if s.names.length ≥ firstTemp then throw "too many locals"
    set { s with names := s.names ++ [x] }
    return s.names.length

def temp : E Nat := do
  let s ← get
  set { s with temps := s.temps + 1 }
  return firstTemp + s.temps

def prim (p : PrimF) (ys : List Nat) : E (List Cmd × Nat) := do
  let s ← get
  let f ← match s.funs.findIdx? (fun | .prim q => p == q | _ => false) with
    | some f => pure f
    | none =>
      set { s with funs := s.funs.push (.prim p) }
      pure s.funs.size
  let x ← temp
  return ([.call x f ys], x)

def lit (k : Int) : E (List Cmd × Nat) := do
  let x ← temp
  return ([.set x (.lit k)], x)

def block (l : List Cmd) : Cmd := l.foldr .seq .skip

/-- x's value is in the local t. -/
def flagged (t : Nat) : E (List Cmd × Test) := do
  let (c, one) ← lit 1
  return (c, .eq t one)

/-! ## Asserting a fact about ints -/

def statable : Entry → Bool
  | .id _ | .int _ => true
  | .bin _ a b => statable a && statable b
  | _ => false

def int (env : String → E Nat) : Entry → E (List Cmd × Nat)
  | .id x => do prim .asInt [← env x]
  | .int k => lit k
  | .bin o a b => do
    let (c, x) ← int env a
    let (d, y) ← int env b
    let (e, z) ← prim (.arith o) [x, y]
    return (c ++ d ++ e, z)
  | _ => throw "a fact that can't be stated"

/-- Asserts c, or nothing if it can't be stated: an assert may be dropped. -/
def assertion (env : String → E Nat) (c : Constr) : E (List Cmd) := do
  let go (a b : Entry) (t : Nat → Nat → Test) : E (List Cmd) := do
    if !statable a || !statable b then return []
    let (c, x) ← int env a
    let (d, y) ← int env b
    return c ++ d ++ [.assert (t x y)]
  match c with
  | .eq a b => go a b .eq
  | .le a b => go a b .le
  | .lt a b => go a b .lt
  | .broadcastsTo .. | .when .. => return []

/-! ## Terms -/

mutual
/-- Whether evaluating it can't go wrong, whatever has been tested before. -/
partial def total : Term → Bool
  | .var _ | .lit _ | .scalar => true
  | .tuple l | .shape l => l.all total
  | _ => false
partial def totalC : Cond → Bool
  | .cmp _ a b => total a && total b
  | .not c => totalC c
  | .and l | .or l => l.all totalC
  | .truth t => total t
end

mutual
partial def term (t : Term) : E (List Cmd × Nat) := do
  match t with
  | .var x => return ([], ← loc x)
  | .lit k => lit k
  | .call f l => do
    let (c, ys) ← terms l
    let s ← get
    let some i := s.funs.findIdx? (fun | .decl g .. => f == g | _ => false)
      | throw s!"{f} isn't declared"
    let .decl _ sigs _ inv one := s.funs[i]! | throw "impossible"
    let params := (sigs.headD default).params
    let env (x : String) : E Nat :=
      match (params.zip ys).find? (·.1.1 == x) with
      | some (_, y) => return y
      | none => throw s!"an invariant about {x}, which isn't an argument"
    let asserts ← inv.mapM (assertion env)
    -- an int may be passed for a float
    let mut coerce := []
    let mut zs := []
    for (y, k) in ys.zipIdx do
      match one, params[k]? with
      | some _, some (_, .array []) =>
        let (c, z) ← prim .asArr [y]
        coerce := coerce ++ c
        zs := zs ++ [z]
      | _, _ => zs := zs ++ [y]
    let x ← temp
    return (c ++ asserts.flatten ++ coerce ++ [.call x i zs], x)
  | .shape l => do
    let (c, ys) ← terms (l.map fun | .splat t => t | t => t)
    let (d, x) ← prim (.shape (l.map fun | .splat _ => true | _ => false)) ys
    return (c ++ d, x)
  | .splat _ => throw "not covered: * outside a shape"
  | .opaque key t => do
    let (c, y) ← term t
    let some k := key | do
      let (d, x) ← prim .opaque [y]
      return (c ++ d, x)
    let k := s!"int {k}"
    if (← get).names.contains k then return (c, ← loc k)
    let (d, x) ← prim .opaque [y]
    let z ← loc k
    return (c ++ d ++ [.set z (.var x)], z)
  | .each => throw "not covered: a comprehension over a shape"
  | .scalar => prim .scalar []
  | .tuple l => do
    let (c, ys) ← terms l
    let u ← temp
    let mut out := c ++ [.set u .unit]
    let mut x := u
    for y in ys.reverse do
      let z ← temp
      out := out ++ [.set z (.pair y x)]
      x := z
    return (out, x)
  | .list l => do
    let (c, ys) ← terms l
    let (d, x) ← prim .list ys
    return (c ++ d, x)
  | .append l t => do
    let (c, y) ← term l
    let (d, z) ← term t
    let (e, x) ← prim .append [y, z]
    return (c ++ d ++ e, x)
  | .stacked l => do
    let (c, y) ← term l
    let (d, x) ← prim .stacked [y]
    return (c ++ d, x)
  | .slice t l => do
    let (c, y) ← term t
    let mut cs := c
    let mut ys := [y]
    let mut parts := []
    for p in l do
      let (k, ts) := match p with
        | .range a b c =>
          (PartK.range a.isSome b.isSome c.isSome, a.toList ++ b.toList ++ c.toList)
        | .point i => (.point, [i])
        | .points l => (.points l.length, l)
        | .ints i => (.ints, [i])
        | .mask m => (.mask, [m])
        | .newAxis => (.newAxis, [])
        | .rest => (.rest, [])
      let (d, zs) ← terms ts
      cs := cs ++ d
      ys := ys ++ zs
      parts := parts ++ [k]
    let (d, x) ← prim (.slice parts) ys
    return (cs ++ d, x)
  | .ifte c a b => do
    let (cs, t) ← cond c
    let x ← temp
    let (a, y) ← term a
    let (b, z) ← term b
    return (cs ++ [.ite t (block (a ++ [.set x (.var y)])) (block (b ++ [.set x (.var z)]))], x)

partial def terms (l : List Term) : E (List Cmd × List Nat) := do
  let l ← l.mapM term
  return ((l.map (·.1)).flatten, l.map (·.2))

partial def cond (c : Cond) : E (List Cmd × Test) := do
  match c with
  | .cmp o a b => do
    let (c, x) ← term a
    let (d, y) ← term b
    let (e, t) ← prim (.cmp o) [x, y]
    let (f, t) ← flagged t
    return (c ++ d ++ e ++ f, t)
  | .not c => do
    let (cs, t) ← cond c
    return (cs, .not t)
  | .and l => junction l true
  | .or l => junction l false
  | .truth t => do
    let (c, y) ← term t
    let (d, t) ← prim .truth [y]
    let (f, t) ← flagged t
    return (c ++ d ++ f, t)

/-- An and, or an or: each operand runs only if those before it don't decide it. -/
partial def junction (l : List Cond) (all : Bool) : E (List Cmd × Test) := do
  match l with
  | [] => do
    let (c, t) ← lit (if all then 1 else 0)
    let (d, t) ← flagged t
    return (c ++ d, t)
  | [c] => cond c
  | c :: l =>
    let (cs, t) ← cond c
    if l.all totalC then
      let mut cs := cs
      let mut t := t
      for c in l do
        let (d, u) ← cond c
        cs := cs ++ d
        t := if all then .and t u else .or t u
      return (cs, t)
    let (ds, u) ← junction l all
    let r ← temp
    let yes := Cmd.set r (.lit 1)
    let no := Cmd.set r (.lit 0)
    let rest := block (ds ++ [.ite u yes no])
    let (f, v) ← flagged r
    return (cs ++ [if all then .ite t rest (block [no]) else .ite t (block [yes]) rest] ++ f, v)
end

/-! ## Statements -/

/-- Moves the locals ys to xs, all at once. -/
def move (xs ys : List String) : E (List Cmd) := do
  let ps := (xs.zip ys).filter fun p => p.1 != p.2
  let ts ← ps.mapM fun p => return (← loc p.1, ← loc p.2, ← temp)
  return ts.map (fun (_, y, t) => Cmd.set t (.var y)) ++ ts.map fun (x, _, t) => .set x (.var t)

mutual
partial def stmts (l : List Stmt) : E (List Cmd) := return (← l.mapM stmt).flatten

partial def stmt (s : Stmt) : E (List Cmd) := do
  match s with
  | .assign x t => do
    let (c, y) ← term t
    return c ++ [.set (← loc x) (.var y)]
  | .ret t => do
    let (c, y) ← term t
    return c ++ [.ret y]
  | .unpack l t => do
    let (c, y) ← term t
    let mut out := c
    let mut sets := []
    for (x, i) in l.zipIdx do
      let (d, z) ← prim (.unpack i l.length) [y]
      out := out ++ d
      sets := sets ++ [Cmd.set (← loc x) (.var z)]
    if l.isEmpty then throw "not covered: unpacking into no names"
    return out ++ sets
  | .assume c => assertion loc c
  | .assert c => do
    let (cs, t) ← cond c
    return cs ++ [.assert t]
  | .cond c a b => do
    let (cs, t) ← cond c
    return cs ++ [.ite t (block (← stmts a)) (block (← stmts b))]
  | .raise => return [.raise]
  | .never => return (← prim .never []).1 ++ [.raise]
  | .brk l => do return (← move ((← get).carried.map (·.1)) l) ++ [.brk]
  | .cont l => do return (← move ((← get).carried.map (·.1)) l) ++ [.cont]
  | .loop carried b => do
    let (c, lo) ← lit 0
    let (d, hi) ← prim .count []
    return c ++ d ++ [.loop (← temp) lo hi (← body carried b)]
  | .range x a b carried l => do
    let (c, lo) ← term a
    let (d, hi) ← term b
    return c ++ d ++ [.loop (← loc x) lo hi (← body carried l)]

partial def body (carried : List (String × String)) (l : List Stmt) : E Cmd := do
  let outer := (← get).carried
  modify fun s => { s with carried }
  let c ← stmts l
  let m ← move (carried.map (·.1)) (carried.map (·.2))
  modify fun s => { s with carried := outer }
  return block (c ++ m)
end

/-- A function's body, which starts by asserting its invariant. -/
def function (d : Decl) (inv : List Constr) (l : List Stmt) : E Cmd := do
  modify fun s => { s with names := d.params.map (·.1), temps := 0, carried := [] }
  let asserts ← inv.mapM (assertion loc)
  return block (asserts.flatten ++ (← stmts l))

/-! ## The program -/

/-- c, a fact about a constructor's ints, for those of a method. -/
def rename (ints : List (String × String)) (c : Constr) : Option Constr :=
  let rec go : Entry → Option Entry
    | .id x => (ints.lookup x).map .id
    | .int k => some (.int k)
    | .bin o a b => do return .bin o (← go a) (← go b)
    | _ => none
  match c with
  | .eq a b => do return .eq (← go a) (← go b)
  | .le a b => do return .le (← go a) (← go b)
  | .lt a b => do return .lt (← go a) (← go b)
  | .broadcastsTo .. | .when .. => none

/-- A return type whose ints have these values, where they're given. -/
partial def Typ.withValues (t : Typ) (values : List (Option Entry)) : Typ :=
  (go t |>.run values).1
where
  go : Typ → StateM (List (Option Entry)) Typ
    | .int => do
      let l ← get
      set l.tail
      return ((l.head?.join).map Typ.intExpr).getD .int
    | .tuple l => return .tuple (← l.mapM go)
    | t => return t

structure Fn where
  name : String
  group : Option String
  claim : Option Claim
  /-- its signature and its body, or why there are none -/
  code : Except String (Sig × Cmd)
  hasBody : Bool
  names : List String
  /-- what it requires besides what's declared -/
  given : List Constr

def elaborate (p : Prog) (cs : List Claim) : Array Callee × List Fn :=
  let groupOf (n : String) := match p.funcs.find? (·.name == n) with
    | some f => f.group.getD n
    | none => n
  let inferred (n : String) : List Constr :=
    let g := groupOf n
    (cs.filter fun c => groupOf c.name == g).foldl
      (fun acc c => acc ++ c.inferred.filter (!acc.contains ·)) []
  -- what its calls assert is proved of each body, like what it asserts itself
  let passes (n : String) : List Constr :=
    let g := groupOf n
    (cs.filter fun c => groupOf c.name == g).foldl
      (fun acc c => acc ++ c.passes.filter (!acc.contains ·)) []
  -- nor are the values of its ints taken on trust: the body must return them
  let returns (n : String) : List (Option Entry) :=
    ((cs.find? fun c => groupOf c.name == groupOf n).map (·.returns)).getD []
  let withPasses (f : Func) : Func :=
    { f with sig := { f.sig with ensures := f.sig.ensures ++ passes f.name
                                 ret := f.sig.ret.withValues (returns f.name) } }
  let p : Prog := { p with funcs := p.funcs.map withPasses }
  let guarantees (n : String) : List Constr :=
    match p.funcs.find? (·.name == n), p.env.find? (·.name == n) with
    | some f, _ => f.sig.requires ++ inferred n ++ f.sig.ensures
    | none, some l => match l.overloads with
      | [d] => d.requires ++ d.ensures
      | _ => []
    | none, none => []
  let invariant (d : Decl) : List Constr :=
    d.invariant ++ d.instances.flatMap fun i => (guarantees i.init).filterMap (rename i.ints)
  let sigOf (f : Func) := f.sig.generic (inferred f.name)
  let user := p.funcs.map fun f =>
    Callee.decl f.name [f.sig] (inferred f.name) (invariant f.sig) (sigOf f).toOption
  let lib := p.env.map fun l =>
    Callee.decl l.name l.overloads [] (invariant (l.overloads.headD default)) none
  let table := (user ++ lib).toArray
  p.funcs.foldl (init := (table, [])) fun (table, out) f =>
    let claim := cs.find? (·.name == f.name)
    let fn code names hasBody : Fn := { name := f.name, group := f.group, claim, code, hasBody, names, given := inferred f.name }
    match f.body with
    | none => (table, out ++ [fn (.error "no body") [] false])
    | some b =>
      match sigOf f with
      | .error m => (table, out ++ [fn (.error s!"not covered: its signature has {m}") [] true])
      | .ok s =>
        match (function f.sig (invariant f.sig) b).run { funs := table } with
        | .ok (c, st) => (st.funs, out ++ [fn (.ok (s, c)) st.names true])
        | .error m => (table, out ++ [fn (.error m) [] true])

end Confirm
