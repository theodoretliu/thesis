import Confirm.IR

/-!
# What a declared signature means

The calculus has no `Drop(A, [i])` or `Broadcasted(A, B)`: a function with such a
type is a family of signatures, one for each kind of argument. `Decl.at` gives the
one for arguments of the given types, whose dims and list variables it treats as
unknowns: what the declaration requires of them, and what it says of the result.
`Prim.at` does the same for Python's own operations. That these say what the
declarations and Python mean is trusted.
-/

namespace Confirm
open ShapeCalculus

/-! ## Building a signature -/

structure B where
  /-- the next variable, and the first that isn't universal -/
  next : Nat := 0
  dims : List (String × Dim) := []
  lists : List (String × Shape) := []
  /-- the parameters' types -/
  params : List (String × Ty) := []
  reqs : List Fact := []
  ens : List Fact := []
  /-- existentials may be made now: every universal has been -/
  result : Bool := false
  /-- dims that are natural since an array has them -/
  nats : List Dim := []
  /-- the variables for sizes written as -1 -/
  holes : List Nat := []

abbrev M := StateT B (Except String)

def fail {α} (m : String) : M α := throw m

def require (φ : Fact) : M Unit := modify fun b =>
  if φ ∈ b.reqs then b else { b with reqs := φ :: b.reqs }
def ensure (φ : Fact) : M Unit := modify fun b => { b with ens := φ :: b.ens }

def newVar : M Nat := do
  let b ← get
  set { b with next := b.next + 1 }
  return b.next

def existential : M Dim := do
  if !(← get).result then fail "a parameter's type needs a dim that isn't known"
  return .var (← newVar)

def requireEq (a b : Dim) : M Unit :=
  if a = b then return () else require (.eq a b)

def orOne (x y : Dim) : Fact := .or (.eq x y) (.eq x (.lit 1))

/-- x is y or 1. -/
def requireOrOne (x y : Dim) : M Unit :=
  if x = y || x = .lit 1 then return () else require (orOne x y)

/-- e is a size, so it isn't negative. -/
def requireNat (e : Dim) : M Unit := do
  match e with
  | .lit k => if 0 ≤ k then return () else fail "a negative size"
  | e =>
    let b ← get
    if b.nats.contains e then return ()
    require (.le (.lit 0) e)

def requirePos (e : Dim) : M Unit :=
  match e with
  | .lit k => if 0 < k then return () else fail "a divisor that isn't positive"
  | e => require (.lt (.lit 0) e)

def isLst : Item → Bool
  | .lst _ => true
  | _ => false

def spread (a : String) : M Shape := do
  match (← get).lists.lookup a with
  | some s => return s
  | none => fail s!"*{a} isn't known"

def idx (i : Idx) : M Int := do
  match i with
  | .inr k => return k
  | .inl x =>
    match (← get).params.lookup x with
    | some (.int (.lit k)) => return k
    | _ => fail s!"the value of the index {x} isn't known"

/-- The position that the index i is, if no list variable makes it unclear. -/
def position (s : Shape) (i : Int) (insert : Bool := false) : M Nat := do
  let len := s.length + if insert then 1 else 0
  let p := if i < 0 then i + len else i
  if p < 0 || p ≥ len then fail "an index out of range, or into dims that aren't known"
  let p := p.toNat
  let depends := if i ≥ 0 then s.take (if insert then p else p + 1) else s.drop p
  if depends.any isLst then fail "an index into dims that aren't known"
  return p

def dimAt (s : Shape) (p : Nat) : M Dim :=
  match s[p]? with
  | some (.dim e) => return e
  | _ => fail "an index into dims that aren't known"

def rankOf (s : Shape) : Dim :=
  if s.any isLst then rankE s else .lit s.length

/-- A dim that's one int. -/
def dimOf : Entry → M Dim
  | .id x => do
    let b ← get
    match b.dims.lookup x, b.params.lookup x with
    | some e, _ => return e
    | none, some (.int e) => return e
    | _, _ => fail s!"{x} isn't known"
  | .int i => return .lit i
  | .bin o a b => do
    let a ← dimOf a
    let b ← dimOf b
    if o matches .div then requirePos b
    return .bin o a b
  | .prod a => return prodE (← spread a)
  | .rank a => return rankOf (← spread a)
  | .index a i => do
    let s ← spread a
    dimAt s (← position s (← idx i))
  | _ => fail "a run of dims where one is expected"

def sizeOf (e : Entry) : M Dim := do
  let d ← dimOf e
  requireNat d
  return d

/-- The broadcast of two shapes, whose items are given from the last. -/
def bcast : Shape → Shape → Shape → M Shape
  | [], rest, acc | rest, [], acc => return rest.reverse ++ acc
  | x :: s, y :: t, acc => do
    if x = y then return ← bcast s t (x :: acc)
    let ones (s : Shape) := s.all (· = .dim (.lit 1))
    match x, y with
    | .dim a, .dim b =>
      if b = .lit 1 then return ← bcast s t (x :: acc)
      if a = .lit 1 then return ← bcast s t (y :: acc)
      require (.or (.eq a b) (.or (.eq a (.lit 1)) (.eq b (.lit 1))))
      let d ← existential
      ensure (.imp (.eq a (.lit 1)) (.eq d b))
      ensure (.imp (.not (.eq a (.lit 1))) (.eq d a))
      ensure (.le (.lit 0) d)
      bcast s t (.dim d :: acc)
    | _, _ =>
      if ones (y :: t) then
        require (.le (.lit (t.length + 1)) (rankE (x :: s)))
        return (x :: s).reverse ++ acc
      if ones (x :: s) then
        require (.le (.lit (s.length + 1)) (rankE (y :: t)))
        return (y :: t).reverse ++ acc
      fail "the broadcast of dims that aren't known"

/-- s broadcasts to t. The items are given from the last. A -1 in t is s's dim. -/
def broadcastsTo (holes : List Dim) : Shape → Shape → M Unit
  | [], _ => return ()
  | x :: s, y :: t => do
    if x ≠ y then
      match x, y with
      | .dim a, .dim b =>
        if holes.contains b then requireEq a b else requireOrOne a b
      | _, _ => fail "whether dims that aren't known broadcast"
    broadcastsTo holes s t
  | _ :: _, [] => fail "too many dims to broadcast"

def shapeOf : Entry → M Shape
  | .spread a => spread a
  | .broadcasted l => do
    let ss ← l.mapM spread
    match ss with
    | [] => fail "a broadcast of nothing"
    | s :: ss => ss.foldlM (fun s t => bcast s.reverse t.reverse []) s
  | .drop a l => do
    let s ← spread a
    let ps ← l.mapM fun i => do position s (← idx i)
    return (s.zipIdx.filter fun p => !ps.contains p.2).map (·.1)
  | .keep a l => do
    let s ← spread a
    let ps ← l.mapM fun i => do position s (← idx i)
    return (s.zipIdx.filter fun p => ps.contains p.2).map (·.1)
  | .permute a l => do
    let s ← spread a
    if s.any isLst then fail "a permutation of dims that aren't known"
    let ps ← l.mapM fun i => do position s (← idx i)
    if ps.length ≠ s.length || !(List.range s.length).all ps.contains then
      fail "not a permutation"
    ps.mapM fun p => return .dim (← dimAt s p)
  | .swap a i j => do
    let s ← spread a
    let p ← position s (← idx i)
    let q ← position s (← idx j)
    let x ← dimAt s p
    let y ← dimAt s q
    return (s.set p (.dim y)).set q (.dim x)
  | .setAt a l d => do
    let s ← spread a
    let d ← sizeOf d
    let ps ← l.mapM fun i => do position s (← idx i)
    return ps.foldl (fun s p => s.set p (.dim d)) s
  | .insertAt a i d => do
    let s ← spread a
    let d ← sizeOf d
    let p ← position s (← idx i) true
    return s.take p ++ .dim d :: s.drop p
  | .broadcast _ | .broadcastDim _ => fail "a dim that broadcasts, in a result"
  | e => return [.dim (← sizeOf e)]

/-! ## Matching a parameter -/

/-- Types of a tuple's items. -/
def tupleItems : Ty → Option (List Ty)
  | .unit => some []
  | .pair a b => (tupleItems b).map (a :: ·)
  | _ => none

/-- A tuple of ints as a shape. -/
def asShape : Ty → Option Shape
  | .shp s => some s
  | τ => (tupleItems τ).bind fun l => l.mapM fun | .int e => some (.dim e) | _ => none

/-- Equations between two runs of dims. -/
def sameItems : Shape → Shape → M Unit
  | [], [] => return ()
  | x :: s, y :: t => do
    match x, y with
    | .dim a, .dim b => requireEq a b
    | x, y => if x ≠ y then fail "a run of dims that may not be the one expected"
    sameItems s t
  | _, _ => fail "another number of dims than expected"

def bound (x : String) : M Bool := do
  let b ← get
  return (b.dims.lookup x).isSome || (b.params.lookup x).isSome

/-- The entry takes these items. One that names something new binds it. -/
def takes (e : Entry) (s : Shape) : M Unit := do
  match e, s with
  | .id x, [.dim d] =>
    if ← bound x then requireEq d (← dimOf e)
    else modify fun b => { b with dims := (x, d) :: b.dims }
  | .broadcastDim x, [.dim d] =>
    if ← bound x then requireOrOne d (← dimOf (.id x))
    else modify fun b => { b with dims := (x, d) :: b.dims }
  | .spread a, s =>
    match (← get).lists.lookup a with
    | some t => sameItems s t
    | none => modify fun b => { b with lists := (a, s) :: b.lists }
  | .broadcast a, s =>
    match (← get).lists.lookup a with
    | some t => broadcastsTo [] s.reverse t.reverse
    | none => modify fun b => { b with lists := (a, s) :: b.lists }
  | .setAt a l (.id x), s =>
    -- a name for the dims there, like gather's index
    if ← bound x then sameItems s (← shapeOf e)
    else
      let t ← spread a
      let ps ← l.mapM fun i => do position t (← idx i)
      let p :: _ := ps | fail "a run of dims with none replaced"
      let d ← dimAt s p
      modify fun b => { b with dims := (x, d) :: b.dims }
      sameItems s (← shapeOf e)
  | .broadcasted _, s | .drop .., s | .keep .., s | .permute .., s | .swap .., s
  | .setAt .., s | .insertAt .., s => do sameItems s (← shapeOf e)
  | e, [.dim d] => do requireEq d (← dimOf e)
  | _, _ => fail "dims that aren't known where one is expected"

/-- How many items the entry takes, or none if that depends on how many there are. -/
def width (e : Entry) : M (Option Nat) := do
  match e with
  | .spread a => return ((← get).lists.lookup a).map (·.length)
  | .broadcast _ => return none
  | .setAt a _ _ => return some (← spread a).length
  | .insertAt a _ _ => return some ((← spread a).length + 1)
  | .broadcasted _ | .drop .. | .keep .. | .permute .. | .swap .. =>
    let b ← get
    let s ← shapeOf e
    set b
    return some s.length
  | _ => return some 1

/-- Gives each entry its items. One of unknown width takes what the others don't. -/
def share (l : List Entry) (s : Shape) : M (List (Entry × Shape)) := do
  let ws ← l.mapM width
  let known := (ws.filterMap id).foldl (· + ·) 0
  let free := (ws.filter (·.isNone)).length
  if free > 1 then fail "two runs of dims whose lengths aren't known"
  if known > s.length || (free = 0 && known ≠ s.length) then
    fail s!"{s.length} dims, not the number expected"
  let rec go : List (Entry × Option Nat) → Shape → List (Entry × Shape)
    | [], _ => []
    | (e, w) :: l, s =>
      let w := w.getD (s.length - (l.filterMap (·.2)).foldl (· + ·) 0)
      (e, s.take w) :: go l (s.drop w)
  return go (l.zip ws) s

def isName : Entry → Bool
  | .id _ | .spread _ => true
  | _ => false

/-- The entries match these items. Names bind first, as the others may use them. -/
def matchDims (l : List Entry) (s : Shape) : M Unit := do
  let ps ← share l s
  for (e, s) in ps do if isName e then takes e s
  for (e, s) in ps do if !isName e then takes e s

def fits : Typ → Ty → M Unit
  | .array l, .arr s => do
    modify fun b => { b with
      nats := (s.filterMap fun | .dim e => some e | _ => none) ++ b.nats }
    matchDims l s
  | .array l, .int _ => matchDims l []   -- an int does as an array with no dims
  | .shape l, τ => do
    match asShape τ with
    | none => fail "not a shape"
    | some s =>
      let mut out := []
      for i in s do
        match i with
        | .dim (.lit (-1)) =>
          -- each shape's are the first ones that aren't in it yet
          match (← get).holes.find? fun h => !out.contains (.dim (.var h)) with
          | some h => out := out ++ [.dim (.var h)]
          | none => fail "a size that's -1"
        | .dim e => requireNat e; out := out ++ [.dim e]
        | .lst A => require (.nneg [.lst A]); out := out ++ [.lst A]
      matchDims l out
  | .int, .int _ => return ()
  | .int, .arr [] => return ()   -- a number, whose value isn't known
  | .intExpr e, .int d => do requireEq d (← dimOf e)
  | .literal i, .int d => requireEq d (.lit i)
  | .optional _, .unit => return ()
  | .optional t, τ => fits t τ
  | .tuple [], .unit => return ()
  | .tuple (t :: ts), .pair a b => do fits t a; fits (.tuple ts) b
  | _, _ => fail "an argument of another kind"

/-! ## What's required and ensured -/

/-- e without the factor x, if it's a product that has x once. -/
def without (x : Nat) : Dim → Option Dim
  | .var y => if x = y then some (.lit 1) else none
  | .bin .mul a b =>
    match without x a, without x b with
    | some a, none => some (.bin .mul a b)
    | none, some b => some (.bin .mul a b)
    | _, _ => none
  | _ => none

def factOf (c : Constr) : M Unit := do
  match c with
  | .eq a b => do
    let a ← dimOf a
    let b ← dimOf b
    require (.eq a b)
    -- a size of -1 is the total over the others' product, which can't be 0
    for h in (← get).holes do
      for e in [a, b] do
        if let some rest := without h e then requirePos rest
  | .le a b => do require (.le (← dimOf a) (← dimOf b))
  | .lt a b => do require (.lt (← dimOf a) (← dimOf b))
  | .broadcastsTo a b => do
    broadcastsTo ((← get).holes.map .var) (← spread a).reverse (← spread b).reverse
  | .when .. => fail "a requirement with a condition"

/-- Something says what each -1 is: an equation about the shape's product, if there's
one, or what broadcasts to it. -/
def holesFound (l : List Constr) : M Unit := do
  let b ← get
  for h in b.holes do
    let has (a : String) := ((b.lists.lookup a).getD []).contains (.dim (.var h))
    let ok := l.any fun
      | .eq (.prod a) (.prod b) => has a != has b
      | .eq (.prod a) _ | .eq _ (.prod a) => has a
      | .broadcastsTo a b => has b && !has a
      | _ => false
    if !ok then fail "a size of -1 that isn't determined"
  if b.holes.length > 1 && l.any (· matches .eq (.prod _) _ | .eq _ (.prod _)) then
    fail "two sizes that are -1"

/-- A fact that holds afterwards. A quotient is only known if its divisor is positive. -/
def assumeOf (c : Constr) : M Unit := do
  let b ← get
  let rec fact : Constr → M (Option Fact)
    | .eq a b => do return some (.eq (← dimOf a) (← dimOf b))
    | .le a b => do return some (.le (← dimOf a) (← dimOf b))
    | .lt a b => do return some (.lt (← dimOf a) (← dimOf b))
    | .broadcastsTo .. => return none
    | .when c p => do
      let some c ← fact c | return none
      let some p ← fact p | return none
      return some (.imp c p)
  let some φ ← fact c | return
  let pos := (← get).reqs.filter (!b.reqs.contains ·)
  modify fun b' => { b' with reqs := b.reqs }
  ensure (pos.foldl (fun φ ψ => .imp ψ φ) φ)

def makeExists (l : List String) : M Unit := do
  for x in l do
    let d ← existential
    ensure (.le (.lit 0) d)
    modify fun b => { b with dims := (x, d) :: b.dims, nats := d :: b.nats }

def tupleTy (l : List Ty) : Ty := l.foldr .pair .unit

/-- The type of a result. -/
partial def result : Typ → M Ty
  | .int => return .int (← existential)
  | .literal i => return .int (.lit i)
  | .intExpr e => return .int (← dimOf e)
  | .tuple l => return tupleTy (← l.mapM result)
  | .optional t => return .opt (← result t)
  | .shape l => return .shp (← l.mapM one).flatten
  | .array l => return .arr (← l.mapM one).flatten
where
  one : Entry → M Shape
    | .broadcastDim x => do
      let v ← dimOf (.id x)
      let d ← existential
      ensure (orOne d v)
      ensure (.le (.lit 0) d)
      return [.dim d]
    | e => shapeOf e

/-- The signature that's been built: n universal variables. -/
def finish (n : Nat) (params : List Ty) (ret : Ty) : M Sig := do
  let b ← get
  if !(b.reqs.all fun φ => decide (φ.scoped n)) then
    fail "a requirement of something that isn't known before the call"
  return { n, params, requires := b.reqs.reverse, ex := b.next - n, ensures := b.ens.reverse, ret }

/-! ## A declaration at given types -/

/-- The number of variables in types whose variables are 0, 1, ... -/
def varsOf (l : List Ty) : Nat :=
  let rec dim : Dim → Nat
    | .var x | .prod x | .rank x => x + 1
    | .lit _ => 0
    | .bin _ a b => max (dim a) (dim b)
  let shape (s : Shape) := s.foldl (fun n => fun | .dim e => max n (dim e) | .lst A => max n (A + 1)) 0
  let rec ty : Ty → Nat
    | .arr s | .shp s => shape s
    | .int e => dim e
    | .intU | .unit => 0
    | .pair a b => max (ty a) (ty b)
    | .opt a => ty a
    | .list e s => max (dim e) (shape s)
  l.foldl (fun n τ => max n (ty τ)) 0

def isInt : Typ → Bool
  | .int | .literal _ | .intExpr _ => true
  | _ => false

/-- How many of a shape's sizes are -1. -/
def holesIn (τ : Ty) : Nat := (((asShape τ).getD []).filter (· = .dim (.lit (-1)))).length

def Decl.at (d : Decl) (extra : List Constr) (args : List Ty) : Except String Sig := do
  if d.params.length ≠ args.length then throw "another number of arguments"
  let m := varsOf args
  let ps := d.params.zip args
  let holes := (ps.map fun p => if p.1.2 matches .shape _ then holesIn p.2 else 0).foldl max 0
  let n := m + holes
  let go : M Sig := do
    let (ints, arrays) := ps.partition (isInt ·.1.2)
    for ((_, t), τ) in ints do if !(t matches .intExpr _) then fits t τ
    for ((_, t), τ) in arrays do fits t τ
    for ((_, t), τ) in ints do if t matches .intExpr _ then fits t τ
    for c in d.requires ++ extra do factOf c
    holesFound d.requires
    modify fun b => { b with result := true }
    makeExists d.exist
    for c in d.ensures do assumeOf c
    let ret ← result d.ret
    for h in (← get).holes do requireNat (.var h)
    finish n args ret
  return (← go.run { next := n, holes := (List.range holes).map (m + ·)
                     params := d.params.zip args |>.map fun p => (p.1.1, p.2) }).1

/-! ## A declaration for any arguments

One signature, for a function whose body is checked: its runs of dims are list
variables. That needs it to have none that depend on how many dims there are. -/

def declared : Typ → M Ty
  | .int => return .int (.var (← newVar))
  | .literal i => return .int (.lit i)
  | .intExpr e => return .int (← dimOf e)
  | .array l => return .arr (← l.mapM one).flatten
  | _ => fail "a parameter that's a shape, a tuple or an Optional"
where
  one : Entry → M Shape
    | .broadcastDim x => do
      let y := Dim.var (← newVar)
      requireOrOne y (← dimOf (.id x))
      return [.dim y]
    | .spread a => spread a
    | .broadcast _ => fail "a run of dims that broadcasts, in a parameter"
    | .broadcasted _ | .drop .. | .keep .. | .permute .. | .swap .. | .setAt .. | .insertAt .. =>
      fail "a run of dims computed from another, in a parameter"
    | e => return [.dim (← dimOf e)]

def Decl.generic (d : Decl) (extra : List Constr) : Except String Sig := do
  let go : M Sig := do
    let mut params := []
    for (x, t) in d.params do
      if isInt t && !(t matches .intExpr _) then
        let τ ← declared t
        modify fun b => { b with params := (x, τ) :: b.params }
    for (_, t) in d.params do
      if let .array l := t then
        for e in l do
          match e with
          | .id x | .broadcastDim x =>
            if !(← bound x) then
              let v ← newVar
              modify fun b => { b with dims := (x, .var v) :: b.dims }
          | .spread a =>
            if ((← get).lists.lookup a).isNone then
              let v ← newVar
              modify fun b => { b with lists := (a, [.lst v]) :: b.lists }
          | _ => pure ()
    for (x, t) in d.params do
      match (← get).params.lookup x with
      | some τ => params := params ++ [τ]
      | none =>
        let τ ← declared t
        params := params ++ [τ]
        if isInt t then modify fun b => { b with params := (x, τ) :: b.params }
    for c in d.requires ++ extra do factOf c
    let n := (← get).next
    modify fun b => { b with result := true }
    makeExists d.exist
    for c in d.ensures do assumeOf c
    -- the body's check shows that the result's dims are natural
    let reqs := (← get).reqs
    let ret ← result d.ret
    let new := (← get).reqs.filter (!reqs.contains ·)
    modify fun b => { b with reqs := reqs ++ new.filter fun φ => !(φ matches .le (.lit 0) _) }
    finish n params ret
  return (← go.run {}).1

/-! ## Python's operations -/

inductive PartK
  | range (a b c : Bool)
  | point
  | points (n : Nat)
  /-- an array of ints, whose dims stand for the one it indexes -/
  | ints
  /-- an array of bools, which takes as many dims as it has -/
  | mask
  | newAxis
  | rest
deriving BEq, Repr

inductive PrimF
  /-- a tuple of ints, some of whose items are spliced in; one item that isn't may
  itself be the tuple -/
  | shape (splats : List Bool)
  | slice (l : List PartK)
  | unpack (i n : Nat)
  /-- a comparison: 1 if it's true, and 0 otherwise -/
  | cmp (o : CmpOp)
  /-- a value's truth. only an int's is modelled -/
  | truth
  /-- the int that a number is -/
  | opaque
  | scalar
  | list
  | append
  | stacked
  /-- how many modules a list has -/
  | count
  /-- what goes wrong if it's reached -/
  | never
  /-- a float parameter's value: an int is a number too -/
  | asArr
  /-- for asserting a fact about ints: something else is an int that isn't known,
  and so is a quotient whose divisor isn't positive -/
  | asInt
  | arith (o : Op)
deriving BEq, Repr

/-- It has one element, so it can be tested, or made an int. -/
def single : Ty → M Unit
  | .arr s => do
    for i in s do
      match i with
      | .dim e => requireEq e (.lit 1)
      | .lst _ => fail "a value that may have more than one element"
  | _ => return ()

def flag (φ : Fact) : M Ty := do
  let d ← existential
  ensure (.imp φ (.eq d (.lit 1)))
  ensure (.imp (.not φ) (.eq d (.lit 0)))
  return .int d

def conj : List Fact → Fact
  | [] => .eq (.lit 0) (.lit 0)
  | [φ] => φ
  | φ :: l => .and φ (conj l)

/-- A dim of x[parts], or the shape of an array of indices. -/
inductive Slot
  | plain (i : Item)
  | indexed (s : Shape)

def Slot.plain? : Slot → Option Item
  | .plain i => some i
  | .indexed _ => none

/-- The dims after those that a mask takes, which have to be its own. -/
def masked : Shape → Shape → M Shape
  | [], s => return s
  | .dim a :: m, .dim b :: s => do
    requireEq a b
    masked m s
  | .lst A :: m, .lst B :: s =>
    if A = B then masked m s else fail "a mask whose dims aren't known to be the array's"
  | _, _ => fail "a mask whose dims aren't known to be the array's"

/-- The dims of x[parts], as a list of x's dims from the first. -/
def slices (parts : List PartK) (s : Shape) (args : List Ty) :
    M (List Slot × Shape × List Ty) := do
  match parts with
  | [] => return ([], s, args)
  | .newAxis :: ps => do
    let (r, s, args) ← slices ps s args
    return (.plain (.dim (.lit 1)) :: r, s, args)
  | .mask :: ps => do
    let .arr m :: args := args | fail "a mask that isn't an array"
    if m.isEmpty then fail "a mask with no dims"
    let rest ← masked m s
    let d ← existential
    ensure (.le (.lit 0) d)
    if let [.dim n] := m then ensure (.le d n)
    let (r, s, args) ← slices ps rest args
    return (.indexed [.dim d] :: r, s, args)
  | p :: ps =>
    let .dim n :: s := s | fail "a slice of dims that aren't known, or too many indices"
    match p with
    | .point =>
      let .int i :: args := args | fail "an index that isn't an int"
      inRange n i
      slices ps s args
    | .points k =>
      for τ in args.take k do
        let .int i := τ | fail "an index that isn't an int"
        inRange n i
      let (r, s, args) ← slices ps s (args.drop k)
      return (.indexed [.dim (.lit k)] :: r, s, args)
    | .ints =>
      match args with
      | .int i :: args =>
        inRange n i
        slices ps s args
      | .arr l :: args =>
        let (r, s, args) ← slices ps s args
        return (.indexed l :: r, s, args)
      | _ => fail "an index that isn't an array of ints"
    | .range a b c =>
      let (a, args) ← get a args
      let (b, args) ← get b args
      let (c, args) ← get c args
      let d ← match a, b, c with
        | none, none, none => pure n
        | _, _, _ => do
          let lo ← match a with | none => pure (Dim.lit 0) | some a => clamp n a
          let hi ← match b with | none => pure n | some b => clamp n b
          let len := if lo = .lit 0 then hi else .bin .sub hi lo
          match c with
          | none | some (.lit 1) =>
            if lo = .lit 0 then pure hi else pure (.bin .max (.lit 0) len)
          | some k => do
            requirePos k
            pure (.bin .max (.lit 0) (.bin .div (.bin .add len (.bin .sub k (.lit 1))) k))
      let (r, s, args) ← slices ps s args
      return (.plain (.dim d) :: r, s, args)
    | _ => fail "a second ..."
where
  inRange (n i : Dim) : M Unit := do
    match i with
    | .lit k =>
      if 0 ≤ k then require (.lt i n) else require (.le (.lit (-k)) n)
    | i =>
      require (.lt i n)
      require (.le (.bin .sub (.lit 0) n) i)
  get (given : Bool) (args : List Ty) : M (Option Dim × List Ty) := do
    if !given then return (none, args)
    match args with
    | .int a :: args => return (some a, args)
    | _ => fail "a slice's bound that isn't an int"
  /-- A bound, which counts from the end if it's negative, within 0 and n. -/
  clamp (n b : Dim) : M Dim := do
    match b with
    | .lit k =>
      if 0 ≤ k then return .bin .min b n
      else return .bin .max (.lit 0) (.bin .add n b)
    | b =>
      let d ← existential
      ensure (.imp (.le (.lit 0) b) (.eq d (.bin .min b n)))
      ensure (.imp (.lt b (.lit 0)) (.eq d (.bin .max (.lit 0) (.bin .add n b))))
      return d

/-- torch's advanced indexing: the arrays of indices broadcast to one shape, which goes
where they are if they're next to each other, and first otherwise. An array with no dims
only drops the dim it indexes. -/
def placed (slots : List Slot) : M Shape := do
  let slots := slots.filter fun | .indexed [] => false | _ => true
  let arrays := slots.filterMap fun | .indexed s => some s | .plain _ => none
  let plain := (·.filterMap Slot.plain?)
  let isPlain := fun s : Slot => s.plain?.isSome
  match arrays with
  | [] => return plain slots
  | s :: ss => do
    let shape ← ss.foldlM (fun s t => bcast s.reverse t.reverse []) s
    let before := slots.takeWhile isPlain
    let rest := slots.drop before.length
    let after := (rest.reverse.takeWhile isPlain).reverse
    let middle := plain (rest.take (rest.length - after.length))
    let before := plain before
    let after := plain after
    if middle.isEmpty then return before ++ shape ++ after
    if ss.any (· != s) && arrays.any (·.all isLst) then
      fail "arrays of indices, one of which may have no dims"
    if !before.isEmpty && middle.all isLst then
      fail "arrays of indices with dims between them that may be none"
    return shape ++ before ++ middle ++ after

def sliced (parts : List PartK) (s : Shape) (args : List Ty) : M Shape := do
  let front := parts.takeWhile (· != .rest)
  let back := (parts.drop front.length).drop 1
  let plain (s : Shape) := s.map Slot.plain
  if back.isEmpty then
    let (r, s, _) ← slices front s args
    return ← placed (r ++ plain s)
  -- how many dims the parts after ... take, whose arguments are the last
  let mut k := 0
  let mut rest := args.drop (front.foldl (fun n p => n + arity p) 0)
  for p in back do
    match p, rest with
    | .newAxis, _ => pure ()
    | .mask, .arr m :: _ =>
      if m.any isLst then fail "a mask after ... with dims that aren't known"
      k := k + m.length
    | _, _ => k := k + 1
    rest := rest.drop (arity p)
  if k > s.length then fail "too many indices"
  let (r, mid, args) ← slices front (s.take (s.length - k)) args
  let (r', _, _) ← slices back (s.drop (s.length - k)) args
  placed (r ++ plain mid ++ r')
where
  arity : PartK → Nat
    | .point | .ints | .mask => 1
    | .points n => n
    | .range a b c => a.toNat + b.toNat + c.toNat
    | .newAxis | .rest => 0

/-- A slice of a tuple's items, whose bounds are numbers. -/
def sliceTuple {α} (parts : List PartK) (l : List α) (lst : α → Bool) (args : List Ty) :
    M (List α ⊕ α) := do
  let len := l.length
  let num : Ty → M Int
    | .int (.lit k) => return k
    | _ => fail "an index into a tuple that isn't a number"
  let pos (i : Int) : M Nat := do
    if l.any lst then
      let p := if i < 0 then i + len else i
      if p < 0 || p > len then fail "a position in a shape that isn't known"
      if (if i < 0 then l.drop p.toNat else l.take p.toNat).any lst then
        fail "a position in a shape that isn't known"
      return p.toNat
    else
      let p := if i < 0 then i + len else i
      return min len p.toNat
  match parts with
  | [.point] =>
    let i ← num (args.headD .unit)
    let p := if i < 0 then i + len else i
    if p < 0 then fail "an index out of range"
    let p := p.toNat
    if (if i < 0 then l.drop p else l.take (p + 1)).any lst then
      fail "a position in a shape that isn't known"
    match l[p]? with
    | some x => return .inr x
    | none => fail "an index out of range"
  | [.range a b false] =>
    let lo ← if a then pos (← num (args.headD .unit)) else pure 0
    let hi ← if b then pos (← num ((args.drop (if a then 1 else 0)).headD .unit)) else pure len
    return .inl ((l.take hi).drop lo)
  | _ => fail "an index of this kind into a tuple"

def PrimF.at (p : PrimF) (args : List Ty) : Except String Sig := do
  let n := varsOf args
  let ints : M (List Dim) := args.mapM fun
    | .int e => return e
    | _ => fail "an int is expected"
  let go : M Sig := do
    match p, args with
    | .shape splats, args => do
      let items (whole : Bool) (τ : Ty) (splat : Bool) : M Shape := do
        match τ, asShape τ with
        | .int e, _ => if splat then fail "an int spliced into a shape" else return [.dim e]
        | _, some s => if splat || whole then return s else fail "a shape as a size"
        | _, _ => fail "a size that isn't an int"
      let l ← (args.zip splats).mapM fun (τ, b) => items (args.length = 1) τ b
      finish n args (.shp l.flatten)
    | .slice parts, .arr s :: rest => do finish n args (.arr (← sliced parts s rest))
    | .slice parts, .shp s :: rest => do
      match ← sliceTuple parts s isLst rest with
      | .inl s => finish n args (.shp s)
      | .inr (.dim e) => finish n args (.int e)
      | .inr _ => fail "a position in a shape that isn't known"
    | .slice parts, τ :: rest => do
      let some l := tupleItems τ | fail "a value that can't be sliced"
      match ← sliceTuple parts l (fun _ => false) rest with
      | .inl l => finish n args (tupleTy l)
      | .inr τ => finish n args τ
    | .unpack i k, [τ] => do
      let l ← match τ with
        | .shp s =>
          if s.any isLst then fail "a shape unpacked whose length isn't known"
          pure (s.filterMap fun | .dim e => some (Ty.int e) | _ => none)
        | τ => match tupleItems τ with
          | some l => pure l
          | none => fail "a value that can't be unpacked"
      if l.length ≠ k then fail s!"{l.length} items unpacked into {k} names"
      finish n args (l.getD i .unit)
    | .cmp o, [.int a, .int b] =>
      finish n args (← flag (match o with | .lt => .lt a b | .le => .le a b | .eq => .eq a b))
    | .cmp o, [a, b] => do
      match o, asShape a, asShape b with
      | .eq, some s, some t =>
        if s.any isLst || t.any isLst then
          let rec go : Shape → Shape → M (List Fact)
            | [], [] => return []
            | .dim a :: s, .dim b :: t => return .eq a b :: (← go s t)
            | .lst A :: s, .lst B :: t => if A = B then go s t else fail "shapes that can't be compared"
            | _, _ => fail "shapes that can't be compared"
          finish n args (← flag (conj (← go s t)))
        else if s.length ≠ t.length then finish n args (.int (.lit 0))
        else
          let l := (s.zip t).filterMap fun | (.dim a, .dim b) => some (Fact.eq a b) | _ => none
          finish n args (← flag (conj l))
      | _, _, _ => do single a; single b; finish n args (.int (← existential))
    | .truth, [.int a] => finish n args (← flag (.not (.eq a (.lit 0))))
    | .truth, args => do
      args.forM single
      finish n args (.int (← existential))
    | .opaque, [.int e] => finish n args (.int e)
    | .opaque, [.arr s] => do single (.arr s); finish n args (.int (← existential))
    | .scalar, _ => finish n [] (.arr [])
    -- an empty list, whose arrays may have any shape
    | .list, [] => finish n [] (.list (.lit 0) [])
    | .list, .arr s :: rest => do
      for τ in rest do
        let .arr t := τ | fail "a list of what isn't an array"
        sameItems t s
      finish n args (.list (.lit args.length) s)
    | .append, [.list e s, .arr t] => do
      if e = .lit 0 then finish n args (.list (.lit 1) t)
      else
        sameItems t s
        finish n args (.list (.bin .add e (.lit 1)) s)
    -- an empty list's arrays have no shape
    | .stacked, [.list e s] => do
      requirePos e
      finish n args (.arr (.dim e :: s))
    | .count, _ => do
      let d ← existential
      ensure (.le (.lit 0) d)
      finish n [] (.int d)
    | .never, _ => do
      require .ff
      finish n [] .unit
    | .asArr, [.int _] => finish n args (.arr [])
    | .asArr, [τ] => finish n args τ
    | .asInt, [.int e] => finish n args (.int e)
    | .asInt, [_] => do finish n args (.int (← existential))
    | .arith .div, [.int a, .int b] => do
      let q := Dim.bin .div a b
      match b with
      | .lit k => if 0 < k then return ← finish n args (.int q)
      | _ => pure ()
      let d ← existential
      ensure (.imp (.lt (.lit 0) b) (.eq d q))
      finish n args (.int d)
    | .arith o, [_, _] => do
      match ← ints with
      | [a, b] => finish n args (.int (.bin o a b))
      | _ => fail "two ints are expected"
    | _, _ => fail "an argument of another kind"
  return (← go.run { next := n, result := true }).1

end Confirm
