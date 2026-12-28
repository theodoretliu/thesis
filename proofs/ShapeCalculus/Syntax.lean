/-!
# Dimensions, shapes, facts and types

The symbolic language of the calculus, its meaning under a valuation, and
substitution. Dimension variables and list variables are numbered separately,
but one bound `n` scopes both.
-/

namespace ShapeCalculus

/-- R relates two lists item by item. -/
inductive All2 {α β : Type} (R : α → β → Prop) : List α → List β → Prop
  | nil : All2 R [] []
  | cons {a b as bs} : R a b → All2 R as bs → All2 R (a :: as) (b :: bs)

inductive Op | add | sub | mul | div | min | max

/-- An int-valued expression. `prod A` and `rank A` are about a list variable. -/
inductive Dim
  | var (x : Nat)
  | lit (k : Int)
  | bin (o : Op) (a b : Dim)
  | prod (A : Nat)
  | rank (A : Nat)

/-- An item of a shape: one dim, or a list variable, which is any number of them. -/
inductive Item
  | dim (e : Dim)
  | lst (A : Nat)

abbrev Shape := List Item

/-- What the solver is asked, and told. -/
inductive Fact
  | ff
  | le (a b : Dim)
  | lt (a b : Dim)
  | eq (a b : Dim)
  | seq (s t : Shape)      -- the same shape
  | nneg (s : Shape)       -- every dim is at least 0
  | not (p : Fact)
  | and (p q : Fact)
  | or (p q : Fact)
  | imp (p q : Fact)

inductive Ty
  | arr (s : Shape)
  | shp (s : Shape)        -- a tuple of ints used as a shape
  | int (e : Dim)          -- the int whose value is e
  | intU                   -- an int about which nothing is known
  | unit
  | pair (a b : Ty)
  | opt (a : Ty)
  | list (e : Dim) (s : Shape)  -- a list of e arrays of shape s

/-! ## Meaning -/

/-- A valuation: an int for each dim variable, ints for each list variable. -/
@[ext] structure Valn where
  d : Nat → Int
  l : Nat → List Int

/-- `/` on `Int` rounds down for a positive divisor, like Python's `//` and
SMT-LIB's `div`. -/
def Op.ap : Op → Int → Int → Int
  | .add, a, b => a + b
  | .sub, a, b => a - b
  | .mul, a, b => a * b
  | .div, a, b => a / b
  | .min, a, b => if a ≤ b then a else b
  | .max, a, b => if a ≤ b then b else a

def iprod : List Int → Int
  | [] => 1
  | x :: l => x * iprod l

def Dim.ev (ρ : Valn) : Dim → Int
  | var x => ρ.d x
  | lit k => k
  | bin o a b => o.ap (a.ev ρ) (b.ev ρ)
  | prod A => iprod (ρ.l A)
  | rank A => (ρ.l A).length

def Item.ev (ρ : Valn) : Item → List Int
  | dim e => [e.ev ρ]
  | lst A => ρ.l A

def evS (ρ : Valn) : Shape → List Int
  | [] => []
  | i :: s => i.ev ρ ++ evS ρ s

def Fact.holds (ρ : Valn) : Fact → Prop
  | ff => False
  | le a b => a.ev ρ ≤ b.ev ρ
  | lt a b => a.ev ρ < b.ev ρ
  | eq a b => a.ev ρ = b.ev ρ
  | seq s t => evS ρ s = evS ρ t
  | nneg s => ∀ x ∈ evS ρ s, 0 ≤ x
  | not p => ¬ p.holds ρ
  | and p q => p.holds ρ ∧ q.holds ρ
  | or p q => p.holds ρ ∨ q.holds ρ
  | imp p q => p.holds ρ → q.holds ρ

/-- Run-time values. An array is its shape: its entries, and its dtype, aren't
modelled. -/
inductive Value
  | arr (s : List Nat)
  | shp (l : List Int)
  | int (k : Int)
  | unit
  | pair (a b : Value)
  | list (ls : List (List Nat))

def nats (l : List Nat) : List Int := l.map Int.ofNat

/-- `τ.has ρ v`: the value v is in the type τ, whose variables have ρ's values. -/
def Ty.has (ρ : Valn) : Ty → Value → Prop
  | arr s, .arr l => evS ρ s = nats l
  | shp s, .shp l => evS ρ s = l
  | int e, .int k => e.ev ρ = k
  | intU, .int _ => True
  | unit, .unit => True
  | pair a b, .pair v w => a.has ρ v ∧ b.has ρ w
  | opt a, v => v = .unit ∨ a.has ρ v
  | list e s, .list ls => e.ev ρ = ls.length ∧ ∀ l ∈ ls, evS ρ s = nats l
  | _, _ => False

/-! ## Substitution -/

structure Subst where
  d : Nat → Dim
  l : Nat → Shape

def Subst.id : Subst := ⟨.var, fun A => [.lst A]⟩

/-- The product of a shape's dims, and their number, as expressions. -/
def prodE : Shape → Dim
  | [] => .lit 1
  | .dim e :: s => .bin .mul e (prodE s)
  | .lst A :: s => .bin .mul (.prod A) (prodE s)

def rankE : Shape → Dim
  | [] => .lit 0
  | .dim _ :: s => .bin .add (.lit 1) (rankE s)
  | .lst A :: s => .bin .add (.rank A) (rankE s)

def Dim.sub (σ : Subst) : Dim → Dim
  | var x => σ.d x
  | lit k => lit k
  | bin o a b => bin o (a.sub σ) (b.sub σ)
  | prod A => prodE (σ.l A)
  | rank A => rankE (σ.l A)

def Item.sub (σ : Subst) : Item → Shape
  | dim e => [dim (e.sub σ)]
  | lst A => σ.l A

def subS (σ : Subst) : Shape → Shape
  | [] => []
  | i :: s => i.sub σ ++ subS σ s

def Fact.sub (σ : Subst) : Fact → Fact
  | ff => ff
  | le a b => le (a.sub σ) (b.sub σ)
  | lt a b => lt (a.sub σ) (b.sub σ)
  | eq a b => eq (a.sub σ) (b.sub σ)
  | seq s t => seq (subS σ s) (subS σ t)
  | nneg s => nneg (subS σ s)
  | not p => not (p.sub σ)
  | and p q => and (p.sub σ) (q.sub σ)
  | or p q => or (p.sub σ) (q.sub σ)
  | imp p q => imp (p.sub σ) (q.sub σ)

def Ty.sub (σ : Subst) : Ty → Ty
  | arr s => arr (subS σ s)
  | shp s => shp (subS σ s)
  | int e => int (e.sub σ)
  | intU => intU
  | unit => unit
  | pair a b => pair (a.sub σ) (b.sub σ)
  | opt a => opt (a.sub σ)
  | list e s => list (e.sub σ) (subS σ s)

/-- The valuation that gives each variable the value of what σ puts for it. -/
def Valn.comp (ρ : Valn) (σ : Subst) : Valn :=
  ⟨fun x => (σ.d x).ev ρ, fun A => evS ρ (σ.l A)⟩

/-! ## Scoping -/

def Dim.scoped (n : Nat) : Dim → Prop
  | var x => x < n
  | lit _ => True
  | bin _ a b => a.scoped n ∧ b.scoped n
  | prod A => A < n
  | rank A => A < n

def scopedS (n : Nat) : Shape → Prop
  | [] => True
  | .dim e :: s => e.scoped n ∧ scopedS n s
  | .lst A :: s => A < n ∧ scopedS n s

def Fact.scoped (n : Nat) : Fact → Prop
  | ff => True
  | le a b | lt a b | eq a b => a.scoped n ∧ b.scoped n
  | seq s t => scopedS n s ∧ scopedS n t
  | nneg s => scopedS n s
  | not p => p.scoped n
  | and p q | or p q | imp p q => p.scoped n ∧ q.scoped n

def Ty.scoped (n : Nat) : Ty → Prop
  | arr s | shp s => scopedS n s
  | int e => e.scoped n
  | intU | unit => True
  | pair a b => a.scoped n ∧ b.scoped n
  | opt a => a.scoped n
  | list e s => e.scoped n ∧ scopedS n s

/-- ρ and ρ' give the first n variables the same values. -/
def Agree (n : Nat) (ρ ρ' : Valn) : Prop :=
  ∀ x, x < n → ρ.d x = ρ'.d x ∧ ρ.l x = ρ'.l x

/-! ## The substitution and coincidence lemmas -/

theorem iprod_append (a b : List Int) : iprod (a ++ b) = iprod a * iprod b := by
  induction a with
  | nil => simp [iprod]
  | cons x l ih => simp [iprod, ih, Int.mul_assoc]

theorem prodE_ev (ρ : Valn) (s : Shape) : (prodE s).ev ρ = iprod (evS ρ s) := by
  induction s with
  | nil => rfl
  | cons i s ih =>
    cases i <;> simp [prodE, Dim.ev, Op.ap, ih, evS, Item.ev, iprod, iprod_append]

theorem rankE_ev (ρ : Valn) (s : Shape) : (rankE s).ev ρ = (evS ρ s).length := by
  induction s with
  | nil => rfl
  | cons i s ih =>
    cases i <;> simp [rankE, Dim.ev, Op.ap, ih, evS, Item.ev] <;> omega

theorem evS_append (ρ : Valn) (s t : Shape) : evS ρ (s ++ t) = evS ρ s ++ evS ρ t := by
  induction s with
  | nil => rfl
  | cons i s ih => simp [evS, ih]

theorem Dim.sub_ev (ρ : Valn) (σ : Subst) (e : Dim) :
    (e.sub σ).ev ρ = e.ev (ρ.comp σ) := by
  induction e with
  | var x => rfl
  | lit k => rfl
  | bin o a b iha ihb => simp [Dim.sub, Dim.ev, iha, ihb]
  | prod A => simp [Dim.sub, Dim.ev, prodE_ev, Valn.comp]
  | rank A => simp [Dim.sub, Dim.ev, rankE_ev, Valn.comp]

theorem subS_ev (ρ : Valn) (σ : Subst) (s : Shape) :
    evS ρ (subS σ s) = evS (ρ.comp σ) s := by
  induction s with
  | nil => rfl
  | cons i s ih =>
    cases i with
    | dim e => simp [subS, Item.sub, evS, Item.ev, ih, Dim.sub_ev]
    | lst A => simp [subS, Item.sub, evS, Item.ev, ih, evS_append]; rfl

theorem Fact.sub_holds (ρ : Valn) (σ : Subst) (p : Fact) :
    (p.sub σ).holds ρ ↔ p.holds (ρ.comp σ) := by
  induction p <;> simp_all [Fact.sub, Fact.holds, Dim.sub_ev, subS_ev]

theorem Ty.sub_has (ρ : Valn) (σ : Subst) (τ : Ty) (v : Value) :
    (τ.sub σ).has ρ v ↔ τ.has (ρ.comp σ) v := by
  induction τ generalizing v with
  | pair a b iha ihb => cases v <;> simp [Ty.sub, Ty.has, iha, ihb]
  | opt a ih => simp [Ty.sub, Ty.has, ih]
  | _ => cases v <;> simp [Ty.sub, Ty.has, Dim.sub_ev, subS_ev]

theorem Agree.refl (n : Nat) (ρ : Valn) : Agree n ρ ρ := fun _ _ => ⟨rfl, rfl⟩

theorem Agree.symm {n ρ ρ'} (h : Agree n ρ ρ') : Agree n ρ' ρ :=
  fun x hx => ⟨(h x hx).1.symm, (h x hx).2.symm⟩

theorem Agree.trans {n ρ ρ' ρ''} (h : Agree n ρ ρ') (h' : Agree n ρ' ρ'') :
    Agree n ρ ρ'' :=
  fun x hx => ⟨(h x hx).1.trans (h' x hx).1, (h x hx).2.trans (h' x hx).2⟩

theorem Agree.mono {m n ρ ρ'} (hm : m ≤ n) (h : Agree n ρ ρ') : Agree m ρ ρ' :=
  fun x hx => h x (Nat.lt_of_lt_of_le hx hm)

theorem Dim.agree {n ρ ρ'} (h : Agree n ρ ρ') {e : Dim} (hs : e.scoped n) :
    e.ev ρ = e.ev ρ' := by
  induction e with
  | var x => exact (h x hs).1
  | lit k => rfl
  | bin o a b iha ihb => simp [Dim.ev, iha hs.1, ihb hs.2]
  | prod A => simp [Dim.ev, (h A hs).2]
  | rank A => simp [Dim.ev, (h A hs).2]

theorem evS_agree {n ρ ρ'} (h : Agree n ρ ρ') {s : Shape} (hs : scopedS n s) :
    evS ρ s = evS ρ' s := by
  induction s with
  | nil => rfl
  | cons i s ih =>
    cases i with
    | dim e => simp [evS, Item.ev, Dim.agree h hs.1, ih hs.2]
    | lst A => simp [evS, Item.ev, (h A hs.1).2, ih hs.2]

theorem Fact.agree {n ρ ρ'} (h : Agree n ρ ρ') {p : Fact} (hs : p.scoped n) :
    p.holds ρ ↔ p.holds ρ' := by
  induction p with
  | ff => exact Iff.rfl
  | le a b | lt a b | eq a b =>
    simp [Fact.holds, Dim.agree h hs.1, Dim.agree h hs.2]
  | seq s t => simp [Fact.holds, evS_agree h hs.1, evS_agree h hs.2]
  | nneg s => simp only [Fact.holds]; rw [evS_agree h hs]
  | not p ih => simp [Fact.holds, ih hs]
  | and p q ihp ihq | or p q ihp ihq | imp p q ihp ihq =>
    simp [Fact.holds, ihp hs.1, ihq hs.2]

theorem Ty.agree {n ρ ρ'} (h : Agree n ρ ρ') {τ : Ty} (hs : τ.scoped n) (v : Value) :
    τ.has ρ v ↔ τ.has ρ' v := by
  induction τ generalizing v with
  | pair a b iha ihb => cases v <;> simp [Ty.has, iha hs.1, ihb hs.2]
  | opt a ih => simp [Ty.has, ih hs]
  | arr s | shp s => cases v <;> simp [Ty.has, evS_agree h hs]
  | int e => cases v <;> simp [Ty.has, Dim.agree h hs]
  | list e s =>
    cases v <;> simp [Ty.has, Dim.agree h hs.1, evS_agree h hs.2]
  | intU | unit => cases v <;> simp [Ty.has]

end ShapeCalculus
