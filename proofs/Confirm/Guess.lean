import Confirm.Elab
import ShapeCalculus.Discharge

/-!
# Guesses

The substitutions at calls, joins and loop invariants that `flow` checks, found
from the hints and the state. Nothing here is trusted: a wrong guess gives an
obligation that doesn't hold.
-/

namespace Confirm
open ShapeCalculus

/-! ## Unification -/

structure Sol where
  d : List (Nat × Dim) := []
  l : List (Nat × Shape) := []

/-- Variables from b on are to be found. -/
def Sol.subst (b : Nat) (s : Sol) : Subst :=
  ⟨fun x => (s.d.lookup x).getD (if x < b then .var x else .lit 0),
   fun A => (s.l.lookup A).getD (if A < b then [.lst A] else [])⟩

def unifyDim (b : Nat) (p e : Dim) (s : Sol) : Sol :=
  match p with
  | .var x => if x < b || (s.d.lookup x).isSome then s else { s with d := (x, e) :: s.d }
  | _ => s

partial def unifyShape (b : Nat) (p t : Shape) (s : Sol) : Sol :=
  let free : Item → Bool
    | .lst A => A ≥ b && (s.l.lookup A).isNone
    | _ => false
  match p, t with
  | .dim d :: p', .dim e :: t' => unifyShape b p' t' (unifyDim b d e s)
  | .lst A :: p', t =>
    if free (.lst A) then
      let width : Item → Nat
        | .lst B => ((s.l.lookup B).map (·.length)).getD 1
        | _ => 1
      let k := t.length - (p'.map width).foldl (· + ·) 0
      unifyShape b p' (t.drop k) { s with l := (A, t.take k) :: s.l }
    else
      let k := match s.l.lookup A with | some u => u.length | none => 1
      unifyShape b p' (t.drop k) s
  | _, _ => s

partial def unify (b : Nat) (p t : Ty) (s : Sol) : Sol :=
  match p, t with
  | .arr p, .arr t | .shp p, .shp t => unifyShape b p t s
  | .int p, .int t => unifyDim b p t s
  | .pair p q, .pair t u => unify b q u (unify b p t s)
  | .opt p, .opt t => unify b p t s
  | .opt p, t => unify b p t s
  | .list e p, .list f t => unifyDim b e f (unifyShape b p t s)
  | _, _ => s

/-- How the state t is an instance of X. -/
def solve (b : Nat) (t X : CS) : Subst :=
  let s := X.env.foldl (init := ({} : Sol)) fun s (x, p) =>
    match look t.env x with
    | some τ => unify b p τ s
    | none => s
  let s := X.facts.foldl (init := s) fun s φ =>
    match φ with
    | .eq p e => unifyDim b p (e.sub (s.subst b)) s
    | _ => s
  s.subst b

/-! ## Calls -/

/-- What's known to equal what, for normal forms. -/
def equations (c : CS) : List (Nat × Dim) := eqs (c.facts.flatMap Fact.flat)

def norm (E : List (Nat × Dim)) (e : Dim) : Poly := simp E 12 e

/-- Replaces each dim by a number if it's known to be one, and otherwise by the first
that it's known to equal. -/
def canon (E : List (Nat × Dim)) (τ : Ty) : StateM (List (Poly × Dim)) Ty := do
  let dim (e : Dim) : StateM (List (Poly × Dim)) Dim := do
    let p := norm E e
    match p.num with
    | some k => return .lit k
    | none =>
      match (← get).find? (·.1 == p) with
      | some (_, d) => return d
      | none => modify (· ++ [(p, e)]); return e
  let shape (s : Shape) := s.mapM (m := StateM _) fun
    | .dim e => do pure (Item.dim (← dim e))
    | i => pure i
  match τ with
  | .arr s => return .arr (← shape s)
  | .shp s => return .shp (← shape s)
  | .int e => return .int (← dim e)
  | .list e s => return .list (← dim e) (← shape s)
  | .pair a b => return .pair (← canon E a) (← canon E b)
  | .opt a => return .opt (← canon E a)
  | τ => return τ

/-- Replaces each dim that isn't a number, and each list variable, by a variable:
its position in the list. -/
def openTy (τ : Ty) : StateM (List (Dim ⊕ Nat)) Ty := do
  let var (x : Dim ⊕ Nat) : StateM (List (Dim ⊕ Nat)) Nat := do
    let l ← get
    match l.findIdx? (· == x) with
    | some i => return i
    | none => set (l ++ [x]); return l.length
  let dim (e : Dim) : StateM (List (Dim ⊕ Nat)) Dim := do
    match e with
    | .lit k => return .lit k
    | e => return .var (← var (.inl e))
  let shape (s : Shape) := s.mapM (m := StateM _) fun
    | .dim e => do pure (Item.dim (← dim e))
    | .lst A => do pure (Item.lst (← var (.inr A)))
  match τ with
  | .arr s => return .arr (← shape s)
  | .shp s => return .shp (← shape s)
  | .int e => return .int (← dim e)
  | .list e s => return .list (← dim e) (← shape s)
  | .pair a b => return .pair (← openTy a) (← openTy b)
  | .opt a => return .opt (← openTy a)
  | τ => return τ

def degree (m : List Dim) : Nat := m.length

/-- m without the factors k, if it has them all. -/
def divM (m k : List Dim) : Option (List Dim) :=
  k.foldl (fun m a => m.bind fun m => if m.contains a then some (m.erase a) else none) (some m)

/-- p / q, if that's a polynomial. -/
partial def divP (p q : Poly) (fuel : Nat := 50) : Option Poly :=
  if p.isEmpty then some []
  else if fuel = 0 then none
  else
    let lead (p : Poly) := p.foldl (fun m t => match m with
      | none => some t
      | some u => if degree t.2 > degree u.2 || (degree t.2 = degree u.2 && compare t.2 u.2 == .gt)
        then some t else m) (none : Option (Int × List Dim))
    match lead p, lead q with
    | some (k, m), some (j, n) =>
      match divM m n with
      | some r =>
        if j ≠ 0 && k % j = 0 then
          (divP (addP p (scaleP (-(k / j)) r q)) q (fuel - 1)).map (insP (k / j) r)
        else none
      | none => none
    | _, _ => none

/-- p and q without the factors that all their terms share, for a quotient of them. -/
def reduced (p q : Poly) : Poly × Poly :=
  match q with
  | [] => (p, q)
  | (k, m) :: _ =>
    let all := p ++ q
    let shared := m.foldl (init := ([] : List Dim)) fun s a =>
      if all.all fun t => (divM t.2 (a :: s)).isSome then a :: s else s
    let g : Int := all.foldl (fun g t => (Int.gcd g t.1 : Int)) 0
    let g := if k < 0 then -g else g
    let less (p : Poly) : Poly := p.map fun (k, m) => (k / g, (divM m shared).getD m)
    if g = 0 then (p, q) else (less p, less q)

/-- What x is, by one of the equations among the requires. -/
def solveFor (E : List (Nat × Dim)) (x : Nat) (reqs : List Fact) : Option Dim :=
  reqs.findSome? fun
    | .eq a b =>
      let p := (Dim.bin .sub a b).poly
      let isX (a : Dim) := a == .var x
      if !p.any (·.2.any isX) then none
      else
        let withX := (p.filter (·.2.any isX)).map fun (k, m) => (k, m.erase (.var x))
        let rest := (p.filter (!·.2.any isX)).map fun (k, m) => (-k, m)
        if withX.any (·.2.any isX) then none
        else
          let q := norm E (Poly.dim withX)
          let t := norm E (Poly.dim rest)
          match divP t q with
          | some r => some r.dim
          | none =>
            let (t, q) := reduced t q
            some (.bin .div t.dim q.dim)
    | _ => none

def call (fs : Array Callee) (f : Nat) (c : CS) (τs : List Ty) (hs : List Hint) :
    Except String (Found Key × List Hint) := do
  let some callee := fs[f]? | throw "impossible"
  let (over, hs) ← match callee, hs with
    | .decl _ (_ :: _ :: _) _ _ _, .over k :: hs => pure (k, hs)
    | .decl _ (_ :: _ :: _) .., _ => throw "no hint says which overload this call takes"
    | _, hs => pure (0, hs)
  let name := match callee with | .decl f .. => f | .prim p => s!"{repr p}"
  match callee with
  | .decl _ _ _ _ (some s) =>
    let sol := (s.params.zip τs).foldl (fun sol (p, τ) => unify 0 p τ sol) {}
    return (.use {} (sol.subst 0), hs)
  | _ =>
    let E := equations c
    let (args, _) := (τs.mapM (canon E)).run []
    let (args, vars) := (args.mapM openTy).run []
    let σ : Subst :=
      ⟨fun x => match vars[x]? with | some (.inl e) => e | _ => .lit 0,
       fun A => match vars[A]? with | some (.inr B) => [.lst B] | _ => []⟩
    let k : Key := ⟨over, args⟩
    let s ← match callee.at k with
      | .ok s => pure s
      | .error m => throw s!"{name}: {m}"
    -- the last variables are sizes written as -1
    let σ := ((List.range s.n).drop vars.length).foldl (init := σ) fun σ hole =>
      let x := c.n + hole
      let reqs := s.requires.map fun φ =>
        φ.sub ⟨fun y => if y ≥ vars.length then .var (c.n + y) else σ.d y, σ.l⟩
      match solveFor E x reqs with
      | some e => ⟨fun y => if y = hole then e else σ.d y, σ.l⟩
      | none => σ
    return (.use k σ, hs)

/-! ## Joins -/

/-- Moves the variables from b on up by k. -/
def shift (b k : Nat) : Subst :=
  ⟨fun x => if x < b then .var x else .var (x + k), fun A => if A < b then [.lst A] else [.lst (A + k)]⟩

structure JS where
  next : Nat
  /-- each new dim, and what it is in each state -/
  new : List (Nat × List Dim) := []

abbrev J := StateT JS Option

def joinDim (l : List Dim) : J Dim := do
  match l with
  | [] => failure
  | e :: es =>
    if es.all (· == e) then return e
    let s ← get
    match s.new.find? (·.2 == l) with
    | some (x, _) => return .var x
    | none =>
      set { next := s.next + 1, new := s.new ++ [(s.next, l)] : JS }
      return .var s.next

/-- The first item of each, and the rest. -/
def heads {α : Type} (l : List (List α)) : Option (List α × List (List α)) := do
  let l ← l.mapM fun | [] => none | x :: s => some (x, s)
  return (l.map (·.1), l.map (·.2))

partial def joinShape (l : List Shape) : J Shape := do
  if l.all (·.isEmpty) then return []
  let (is, rest) ← heads l
  let i ← match is with
    | .lst A :: is => if is.all (· == .lst A) then pure (Item.lst A) else failure
    | is => do
      let ds ← is.mapM (m := J) fun | .dim e => pure e | _ => failure
      pure (Item.dim (← joinDim ds))
  return i :: (← joinShape rest)

partial def joinTy (l : List Ty) : J Ty := do
  match l with
  | [] => failure
  | τ :: τs =>
    if τs.all (· == τ) then return τ
    if l.any (· matches .unit | .opt _) then
      let rest := l.filterMap fun | .unit => none | .opt τ => some τ | τ => some τ
      -- the types of the states that have one: a dim must be the same in those
      match rest with
      | [] => return .unit
      | τ :: τs => if τs.all (· == τ) then return .opt τ else failure
    match τ with
    | .arr _ =>
      return .arr (← joinShape (← l.mapM (m := J) fun | .arr s => pure s | _ => failure))
    | .shp _ =>
      return .shp (← joinShape (← l.mapM (m := J) fun | .shp s => pure s | _ => failure))
    | .int _ | .intU =>
      if l.any (· matches .intU) then return .intU
      return .int (← joinDim (← l.mapM (m := J) fun | .int e => pure e | _ => failure))
    | .pair _ _ =>
      let ps ← l.mapM (m := J) fun | .pair a b => pure (a, b) | _ => failure
      return .pair (← joinTy (ps.map (·.1))) (← joinTy (ps.map (·.2)))
    | .list _ _ =>
      let ps ← l.mapM (m := J) fun | .list e s => pure (e, s) | _ => failure
      -- an empty list does for one of any shape
      let full := ps.filter (·.1 != .lit 0)
      let e ← joinDim (ps.map (·.1))
      return .list e (← joinShape (full.map (·.2)))
    | _ => failure

/-- A state that covers them all: a new variable, at b, says which one it is. -/
def join (b : Nat) (cs : List CS) : Except String (CS × List Subst) := do
  let offsets : List Nat × Nat := cs.foldl (fun (l, k) c => (l ++ [k], k + (c.n - b))) ([], 1)
  let subs : List Subst := offsets.1.map (shift b)
  let next := b + offsets.2
  let moved : List (List Fact × List (Nat × Ty)) := (cs.zip subs).map fun (c, σ) =>
    (c.facts.map (·.sub σ), c.env.map fun p => (p.1, p.2.sub σ))
  let w := Dim.var b
  let some first := moved.head? | throw "impossible"
  let common := first.1.filter fun φ => moved.all (·.1.contains φ)
  let (env, js) := first.2.foldl (init := ([], ({ next } : JS))) fun (env, js) (x, _) =>
    match moved.mapM fun m => look m.2 x with
    | none => (env, js)
    | some τs =>
      match (joinTy τs).run js with
      | some (τ, js) => (env ++ [(x, τ)], js)
      | none => (env, js)
  let guarded := (moved.zipIdx.map fun (m, i) =>
    let own := m.1.filter (!common.contains ·)
      ++ js.new.filterMap fun (x, l) => (l[i]?).map (Fact.eq (.var x))
    own.map (Fact.imp (.eq w (.lit i)))).flatten
  let facts := guarded ++ [.le (.lit 0) w, .lt w (.lit cs.length)] ++ common
  let θs := (cs.zip offsets.1).zipIdx.map fun ((c, k), i) =>
    ({ d := fun x =>
        if x < b then .var x
        else if x = b then .lit i
        else if b + k ≤ x && x < b + k + (c.n - b) then .var (x - k)
        else match js.new.lookup x with
          | some l => (l.getD i (.lit 0)).sub (unshift b k)
          | none => .lit 0
       l := fun A =>
        if A < b then [.lst A]
        else if b + k ≤ A && A < b + k + (c.n - b) then [.lst (A - k)] else [] } : Subst)
  return (⟨js.next, facts, env⟩, θs)
where
  unshift (b k : Nat) : Subst :=
    ⟨fun x => if x < b then .var x else .var (x - k), fun A => if A < b then [.lst A] else [.lst (A - k)]⟩

/-! ## Loop invariants -/

partial def assigned : Cmd → List Nat
  | .seq a b | .ite _ a b => assigned a ++ assigned b
  | .set x _ | .call x _ _ => [x]
  | .loop x _ _ c => x :: assigned c
  | _ => []

/-- The dims and ints of a type, as the checker counts them for an amount. -/
def ints : Ty → List Dim
  | .arr s => s.filterMap fun | .dim e => some e | _ => none
  | .int e => [e]
  | .pair a b => ints a ++ ints b
  | .opt a => ints a
  | .list e s => e :: s.filterMap fun | .dim e => some e | _ => none
  | _ => []

structure IS where
  next : Nat
  facts : List Fact := []

abbrev I := StateT IS (Except String)

/-- What e is after i iterations. -/
def grow (c : CS) (i : Dim) (peeled : Bool) (e : Dim) (a b : Amount) : I Dim := do
  let value (a : Amount) : I Dim :=
    match a with
    | .lit k => return .lit k
    | .at x k => match (look c.env x).bind fun τ => (ints τ)[k]? with
      | some e => return e
      | none => throw "an amount that isn't there"
  let by_ (i k : Dim) (e : Dim) : Dim :=
    match k with
    | .lit 0 => e
    | .lit 1 => .bin .add e i
    | k => .bin .add e (.bin .mul i k)
  let first ← value a
  let step ← value b
  if !peeled || first == step then return by_ i step e
  let s ← get
  let x := Dim.var s.next
  let later := by_ (.bin .sub i (.lit 1)) step (.bin .add e first)
  set { next := s.next + 1, facts := .imp (.eq i (.lit 0)) (.eq x e) ::
    .imp (.le (.lit 1) i) (.eq x later) :: s.facts : IS }
  return x

partial def growTy (c : CS) (i : Dim) (peeled : Bool) (τ : Ty) (a b : Change) : I Ty := do
  let amounts (n : Nat) (c : Change) : I (List Amount) :=
    match c with
    | .keep => return List.replicate n (.lit 0)
    | .dims l => if l.length = n then return l else throw "a change to another number of dims"
    | .int a => return [a]
    | _ => throw "a change of another kind"
  let shape (s : Shape) (as bs : List Amount) : I Shape :=
    (s.zip (as.zip bs)).mapM fun (x, (a, b)) => do
      match x with
      | .dim e => pure (Item.dim (← grow c i peeled e a b))
      | x => pure x
  if a matches .keep && b matches .keep then return τ
  match τ with
  | .arr s => return .arr (← shape s (← amounts s.length a) (← amounts s.length b))
  | .shp s => return .shp (← shape s (← amounts s.length a) (← amounts s.length b))
  | .int e =>
    match ← amounts 1 a, ← amounts 1 b with
    | [a], [b] => return .int (← grow c i peeled e a b)
    | _, _ => throw "a change of another kind"
  | .list e s =>
    match ← amounts (s.length + 1) a, ← amounts (s.length + 1) b with
    | a :: as, b :: bs => return .list (← grow c i peeled e a b) (← shape s as bs)
    | _, _ => throw "a change of another kind"
  | τ =>
    let some l := tupleItems τ | throw "a change of another kind"
    let parts (c : Change) : List Change := match c with
      | .tup l => l
      | _ => List.replicate l.length .keep
    return tupleTy (← (l.zip ((parts a).zip (parts b))).mapM fun (τ, a, b) =>
      growTy c i peeled τ a b)

/-- The state at the start of iteration `var c.n`: what the body assigns is only
known if the hint says how it changes. -/
def invariant (c : CS) (x : Nat) (changes : List (Nat × Option (Change × Change)))
    (peeled : Bool) (body : Cmd) : Except String CS := do
  let changed := x :: assigned body
  let i := Dim.var c.n
  let go : I (List (Nat × Ty)) := c.env.filterMapM fun (x, τ) => do
    match changes.lookup x with
    | some none =>
      let s ← get
      set { s with next := s.next + 1 }
      return some (x, .int (.var s.next))
    | some (some (a, b)) => return some (x, ← growTy c i peeled τ a b)
    | none => return if changed.contains x then none else some (x, τ)
  let (env, s) ← go.run { next := c.n + 1 }
  return ⟨s.next, s.facts ++ c.facts, env⟩

/-- What a dim is if the slices that it comes from are within their dims, so that
x[a:b] has b - a entries. That's only a guess, like the shape that it's for. -/
def within (fs : List Fact) : Nat → Dim → Dim
  | 0, d => d
  | n + 1, d => match d with
    | .bin .max (.lit 0) a => within fs n a
    | .bin o a b => .bin o (within fs n a) (within fs n b)
    | .var x =>
      (fs.findSome? fun
        | .imp (.le (.lit 0) _) (.eq (.var y) (.bin .min b _)) => if x = y then some b else none
        | _ => none).getD d
    | d => d

/-- An empty list's arrays may have any shape, so it's given that of the arrays that
the first iteration appends, found by checking it. -/
def seed (p : Setup Key) (c : CS) (x : Nat) (a : Dim) (h : LoopHint) (body : Cmd) : CS :=
  let empty := c.env.filter fun (y, τ) => (h.carried.lookup y).isSome &&
    (match τ with | .list (.lit 0) _ => true | _ => false)
  if empty.isEmpty then c
  else
    let start := (c.set x (.int a)).learn
    match flow p 10000 start body (if h.peeled then h.a else h.b) with
    | .error _ => c
    | .ok (o, _) =>
      match o.norm ++ o.cont with
      | [] => c
      | t :: _ =>
        let E := equations t
        let outer (d : Dim) : Option Dim :=
          if d.scoped c.n then some d
          else
            let d := (norm E d).dim
            if d.scoped c.n then some d
            else
              let d := (norm E (within t.facts 12 d)).dim
              if d.scoped c.n then some d else none
        let item : Item → Option Item
          | .dim d => (outer d).map .dim
          | .lst A => if A < c.n then some (.lst A) else none
        { c with env := c.env.map fun (y, τ) =>
            match τ, look t.env y with
            | .list (.lit 0) s, some (.list _ s') =>
              if empty.any (·.1 == y) then (y, .list (.lit 0) ((s'.mapM item).getD s)) else (y, τ)
            | _, _ => (y, τ) }

/-- depth is how many loops deep an empty list may be given a shape. -/
def guess (fs : Array Callee) : (depth : Nat) → Guess Key
  | 0 => ⟨call fs, join, fun c x _ h => invariant c x h.carried h.peeled, solve⟩
  | n + 1 =>
    let p : Setup Key := ⟨guess fs n, inst fs, ⟨0, [], []⟩, 0⟩
    { guess fs n with
      inv := fun c x a h body => invariant (seed p c x a h body) x h.carried h.peeled body }

end Confirm
