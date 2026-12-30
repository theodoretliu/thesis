import ShapeCalculus.Syntax

/-!
# Programs and their small-step semantics

Commands over mutable locals, run by a machine with a stack. Arrays are their
shapes. A primitive is partial: outside its domain it goes to `err`, the shape
error. So does anything else that would go wrong with a value's kind, such as an
unbound local, projecting from an int, or falling off the end of a function.
`raise` and a failed `assert` stop the program without a shape error.
-/

namespace ShapeCalculus

abbrev Env := Nat → Option Value

def upd {α : Type} (η : Nat → Option α) (x : Nat) (v : α) : Nat → Option α :=
  fun y => if y = x then some v else η y

/-- Right-hand sides that are about the kind of a value, not its shape. -/
inductive Rhs
  | var (y : Nat)
  | lit (k : Int)
  | unit
  | pair (y z : Nat)
  | fst (y : Nat)
  | snd (y : Nat)

def Rhs.ev (η : Env) : Rhs → Option Value
  | var y => η y
  | lit k => some (.int k)
  | unit => some .unit
  | pair y z =>
    match η y, η z with
    | some v, some w => some (.pair v w)
    | _, _ => none
  | fst y => match η y with | some (.pair v _) => some v | _ => none
  | snd y => match η y with | some (.pair _ w) => some w | _ => none

/-- Tests of ints. A test of anything else is a primitive that returns 0 or 1. -/
inductive Test
  | le (y z : Nat)
  | lt (y z : Nat)
  | eq (y z : Nat)
  | not (b : Test)
  | and (a b : Test)
  | or (a b : Test)

def cmpInts (η : Env) (y z : Nat) (f : Int → Int → Bool) : Option Bool :=
  match η y, η z with
  | some (.int a), some (.int b) => some (f a b)
  | _, _ => none

def both (f : Bool → Bool → Bool) : Option Bool → Option Bool → Option Bool
  | some a, some b => some (f a b)
  | _, _ => none

def Test.ev (η : Env) : Test → Option Bool
  | le y z => cmpInts η y z (fun a b => decide (a ≤ b))
  | lt y z => cmpInts η y z (fun a b => decide (a < b))
  | eq y z => cmpInts η y z (fun a b => decide (a = b))
  | not b => (b.ev η).map (!·)
  | and a b => both (· && ·) (a.ev η) (b.ev η)
  | or a b => both (· || ·) (a.ev η) (b.ev η)

inductive Cmd
  | skip
  | seq (a b : Cmd)
  | set (x : Nat) (r : Rhs)
  | call (x f : Nat) (ys : List Nat)     -- x = f(ys)
  | ret (y : Nat)
  | raise
  | assert (b : Test)
  | ite (b : Test) (c₁ c₂ : Cmd)
  | loop (x y z : Nat) (c : Cmd)         -- for x in range(y, z): c
  | brk
  | cont

/-- a and then b, with b after the last command of a: (x; y); b is x; (y; b). -/
def Cmd.andThen : Cmd → Cmd → Cmd
  | .seq x y, b => .seq x (y.andThen b)
  | a, b => .seq a b

/-- A primitive: the arguments it accepts, and what it may return for them. It
always returns something for arguments it accepts. -/
structure Prim where
  dom : List Value → Prop
  out : List Value → Value → Prop
  total : ∀ vs, dom vs → ∃ v, out vs v

/-- A function is a body, whose locals 0, 1, ... start as its arguments, or a
primitive. -/
structure Program where
  fn : Nat → Option Cmd
  prim : Nat → Prim

inductive Stack
  | nil
  | seq (c : Cmd) (K : Stack)
  /-- in a loop's body: the next value of x, and where to stop -/
  | loop (x : Nat) (c : Cmd) (i hi : Int) (K : Stack)
  /-- in a call: where its result goes, and the caller's locals -/
  | call (x : Nat) (η : Env) (K : Stack)

inductive Cfg
  | run (c : Cmd) (η : Env) (K : Stack)
  | iter (x : Nat) (c : Cmd) (i hi : Int) (η : Env) (K : Stack)
  | retv (v : Value) (K : Stack)
  | fin (v : Value)    -- the program returned v
  | halt               -- it raised an exception that isn't a shape error
  | err                -- a shape error

def args (η : Env) : List Nat → Option (List Value)
  | [] => some []
  | y :: ys =>
    match η y, args η ys with
    | some v, some vs => some (v :: vs)
    | _, _ => none

def bind (vs : List Value) : Env := fun x => vs[x]?

inductive Step (P : Program) : Cfg → Cfg → Prop
  | seq {a b η K} : Step P (.run (.seq a b) η K) (.run a η (.seq b K))
  | skipSeq {c η K} : Step P (.run .skip η (.seq c K)) (.run c η K)
  | skipLoop {η x c i hi K} :
      Step P (.run .skip η (.loop x c i hi K)) (.iter x c i hi η K)
  | skipNil {η} : Step P (.run .skip η .nil) .err
  | skipCall {η x η' K} : Step P (.run .skip η (.call x η' K)) .err
  | set {x r η K v} : r.ev η = some v →
      Step P (.run (.set x r) η K) (.run .skip (upd η x v) K)
  | setErr {x r η K} : r.ev η = none → Step P (.run (.set x r) η K) .err
  | callFn {x f ys η K vs c} : args η ys = some vs → P.fn f = some c →
      Step P (.run (.call x f ys) η K) (.run c (bind vs) (.call x η K))
  | callPrim {x f ys η K vs v} : args η ys = some vs → P.fn f = none →
      (P.prim f).dom vs → (P.prim f).out vs v →
      Step P (.run (.call x f ys) η K) (.run .skip (upd η x v) K)
  | callErr {x f ys η K vs} : args η ys = some vs → P.fn f = none →
      ¬ (P.prim f).dom vs → Step P (.run (.call x f ys) η K) .err
  | callArgs {x f ys η K} : args η ys = none →
      Step P (.run (.call x f ys) η K) .err
  | ret {y η K v} : η y = some v → Step P (.run (.ret y) η K) (.retv v K)
  | retErr {y η K} : η y = none → Step P (.run (.ret y) η K) .err
  | raise {η K} : Step P (.run .raise η K) .halt
  | assertT {b η K} : b.ev η = some true →
      Step P (.run (.assert b) η K) (.run .skip η K)
  | assertF {b η K} : b.ev η = some false → Step P (.run (.assert b) η K) .halt
  | assertErr {b η K} : b.ev η = none → Step P (.run (.assert b) η K) .err
  | iteT {b c₁ c₂ η K} : b.ev η = some true →
      Step P (.run (.ite b c₁ c₂) η K) (.run c₁ η K)
  | iteF {b c₁ c₂ η K} : b.ev η = some false →
      Step P (.run (.ite b c₁ c₂) η K) (.run c₂ η K)
  | iteErr {b c₁ c₂ η K} : b.ev η = none →
      Step P (.run (.ite b c₁ c₂) η K) .err
  | loop {x y z c η K i hi} : η y = some (.int i) → η z = some (.int hi) →
      Step P (.run (.loop x y z c) η K) (.iter x c i hi η K)
  | loopErr {x y z c η K} :
      (¬ ∃ i hi, η y = some (.int i) ∧ η z = some (.int hi)) →
      Step P (.run (.loop x y z c) η K) .err
  | iterMore {x c i hi η K} : i < hi →
      Step P (.iter x c i hi η K) (.run c (upd η x (.int i)) (.loop x c (i + 1) hi K))
  | iterDone {x c i hi η K} : ¬ i < hi →
      Step P (.iter x c i hi η K) (.run .skip η K)
  | brkSeq {η c K} : Step P (.run .brk η (.seq c K)) (.run .brk η K)
  | brkLoop {η x c i hi K} :
      Step P (.run .brk η (.loop x c i hi K)) (.run .skip η K)
  | brkNil {η} : Step P (.run .brk η .nil) .err
  | brkCall {η x η' K} : Step P (.run .brk η (.call x η' K)) .err
  | contSeq {η c K} : Step P (.run .cont η (.seq c K)) (.run .cont η K)
  | contLoop {η x c i hi K} :
      Step P (.run .cont η (.loop x c i hi K)) (.iter x c i hi η K)
  | contNil {η} : Step P (.run .cont η .nil) .err
  | contCall {η x η' K} : Step P (.run .cont η (.call x η' K)) .err
  | retSeq {v c K} : Step P (.retv v (.seq c K)) (.retv v K)
  | retLoop {v x c i hi K} : Step P (.retv v (.loop x c i hi K)) (.retv v K)
  | retCall {v x η K} : Step P (.retv v (.call x η K)) (.run .skip (upd η x v) K)
  | retNil {v} : Step P (.retv v .nil) (.fin v)

inductive Steps (P : Program) : Cfg → Cfg → Prop
  | refl {c} : Steps P c c
  | step {a b c} : Step P a b → Steps P b c → Steps P a c

def Cfg.final : Cfg → Prop
  | .fin _ | .halt | .err => True
  | _ => False

/-- Every configuration that isn't final has a step: the machine is never stuck,
so going wrong always shows as `err`. -/
theorem progress (P : Program) (c : Cfg) : c.final ∨ ∃ c', Step P c c' := by
  cases c with
  | fin v => exact .inl trivial
  | halt => exact .inl trivial
  | err => exact .inl trivial
  | retv v K => right; cases K <;> exact ⟨_, by constructor⟩
  | iter x c i hi η K =>
    right
    by_cases h : i < hi
    · exact ⟨_, .iterMore h⟩
    · exact ⟨_, .iterDone h⟩
  | run c η K =>
    right
    cases c with
    | skip => cases K <;> exact ⟨_, by constructor⟩
    | brk => cases K <;> exact ⟨_, by constructor⟩
    | cont => cases K <;> exact ⟨_, by constructor⟩
    | raise => exact ⟨_, .raise⟩
    | seq a b => exact ⟨_, .seq⟩
    | set x r =>
      cases h : r.ev η with
      | none => exact ⟨_, .setErr h⟩
      | some v => exact ⟨_, .set h⟩
    | ret y =>
      cases h : η y with
      | none => exact ⟨_, .retErr h⟩
      | some v => exact ⟨_, .ret h⟩
    | assert b =>
      cases h : b.ev η with
      | none => exact ⟨_, .assertErr h⟩
      | some v => cases v; exact ⟨_, .assertF h⟩; exact ⟨_, .assertT h⟩
    | ite b c₁ c₂ =>
      cases h : b.ev η with
      | none => exact ⟨_, .iteErr h⟩
      | some v => cases v; exact ⟨_, .iteF h⟩; exact ⟨_, .iteT h⟩
    | loop x y z c =>
      by_cases h : ∃ i hi, η y = some (.int i) ∧ η z = some (.int hi)
      · obtain ⟨i, hi, h₁, h₂⟩ := h; exact ⟨_, .loop h₁ h₂⟩
      · exact ⟨_, .loopErr h⟩
    | call x f ys =>
      cases h : args η ys with
      | none => exact ⟨_, .callArgs h⟩
      | some vs =>
        cases hf : P.fn f with
        | some c => exact ⟨_, .callFn h hf⟩
        | none =>
          by_cases hd : (P.prim f).dom vs
          · obtain ⟨v, hv⟩ := (P.prim f).total vs hd
            exact ⟨_, .callPrim h hf hd hv⟩
          · exact ⟨_, .callErr h hf hd⟩

end ShapeCalculus
