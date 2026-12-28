import ShapeCalculus.Matching

/-!
# List functions of shapes, and broadcasting

What a signature says with `Drop(A, i)`, `SetAt(A, i, d)`, `Broadcasted(A, B)` and
the like is worked out at the call, from A's items. These show that what's worked
out is what the function gives for every value of the list variables among them:
an index is resolved only from a side with no list variable before it.
-/

namespace ShapeCalculus

/-- The item at index i, from the left, with what's before and after it. Every
item before it must be one dim. -/
def atLeft : Shape → Nat → Option (Shape × Dim × Shape)
  | .dim e :: s, 0 => some ([], e, s)
  | .dim e :: s, i + 1 => (atLeft s i).map fun (a, x, b) => (.dim e :: a, x, b)
  | _, _ => none

/-- Python's index: a negative one counts from the end. -/
def resolve (s : Shape) : Int → Option (Shape × Dim × Shape)
  | .ofNat i => atLeft s i
  | .negSucc i => (atLeft s.reverse i).map fun (a, x, b) => (b.reverse, x, a.reverse)

def position (len : Nat) (i : Int) : Int := if 0 ≤ i then i else len + i

theorem atLeft_sound {s i a x b} (h : atLeft s i = some (a, x, b)) :
    s = a ++ .dim x :: b ∧ ∀ ρ, (evS ρ a).length = i := by
  fun_induction atLeft s i generalizing a x b with
  | case1 e s => simp at h; obtain ⟨rfl, rfl, rfl⟩ := h; exact ⟨rfl, fun _ => rfl⟩
  | case2 e s i ih =>
    simp only [Option.map_eq_some_iff, Prod.exists, Prod.mk.injEq] at h
    obtain ⟨a', x', b', h, rfl, rfl, rfl⟩ := h
    obtain ⟨rfl, hl⟩ := ih h
    exact ⟨rfl, fun ρ => by simp [evS, Item.ev, hl ρ]⟩
  | case3 => simp at h

theorem evS_reverse_length (ρ : Valn) (s : Shape) :
    (evS ρ s.reverse).length = (evS ρ s).length := by
  induction s with
  | nil => rfl
  | cons i s ih => simp [evS_append, evS, ih]; omega

/-- A resolved index is the run-time one, whatever the list variables are. -/
theorem resolve_sound {s i a x b} (h : resolve s i = some (a, x, b)) (ρ : Valn) :
    evS ρ s = evS ρ a ++ x.ev ρ :: evS ρ b ∧
    position (evS ρ s).length i = (evS ρ a).length := by
  cases i with
  | ofNat i =>
    obtain ⟨rfl, hl⟩ := atLeft_sound h
    refine ⟨by simp [evS_append, evS, Item.ev], ?_⟩
    have : (0 : Int) ≤ Int.ofNat i := Int.natCast_nonneg i
    simp [position, hl ρ]
  | negSucc i =>
    simp only [resolve, Option.map_eq_some_iff, Prod.exists, Prod.mk.injEq] at h
    obtain ⟨a', x', b', h, rfl, rfl, rfl⟩ := h
    obtain ⟨hs, hl⟩ := atLeft_sound h
    have hs : s = b'.reverse ++ .dim x' :: a'.reverse := by
      have := congrArg List.reverse hs
      simpa using this
    subst hs
    have hl' := evS_reverse_length ρ a'
    have := hl ρ
    refine ⟨by simp [evS_append, evS, Item.ev], ?_⟩
    have : ¬ (0 : Int) ≤ Int.negSucc i := by omega
    simp only [position, this, ite_false]
    simp [evS_append, evS, Item.ev]
    omega

/-- Drop(A, i), SetAt(A, i, d), and A[i], as run on a shape. -/
def dropIx (l : List Int) (i : Int) : List Int := l.eraseIdx (position l.length i).toNat
def setIx (l : List Int) (i x : Int) : List Int := l.set (position l.length i).toNat x
def getIx (l : List Int) (i : Int) : Option Int := l[(position l.length i).toNat]?

theorem list_fns_sound {s i a x b} (h : resolve s i = some (a, x, b)) (e : Dim) (ρ : Valn) :
    dropIx (evS ρ s) i = evS ρ (a ++ b) ∧
    setIx (evS ρ s) i (e.ev ρ) = evS ρ (a ++ .dim e :: b) ∧
    getIx (evS ρ s) i = some (x.ev ρ) := by
  obtain ⟨h₁, h₂⟩ := resolve_sound h ρ
  simp only [dropIx, setIx, getIx, h₂, Int.toNat_natCast]
  rw [h₁]
  simp [evS_append, evS, Item.ev, List.eraseIdx_append_of_length_le, List.set_append_right]

/-! ## Broadcasting

Shapes are aligned from the right, so these work on them reversed. -/

/-- numpy's rule, on reversed shapes. A dim of 1 stretches to the other, even 0. -/
def bcast : List Int → List Int → Option (List Int)
  | [], b => some b
  | a, [] => some a
  | x :: a, y :: b =>
    if x = 1 then (bcast a b).map (y :: ·)
    else if y = 1 ∨ x = y then (bcast a b).map (x :: ·)
    else none

/-- A reversed shape's reversed dims. -/
def evR (ρ : Valn) : Shape → List Int
  | [] => []
  | i :: s => (i.ev ρ).reverse ++ evR ρ s

theorem evR_append (ρ : Valn) (s t : Shape) : evR ρ (s ++ t) = evR ρ s ++ evR ρ t := by
  induction s with
  | nil => rfl
  | cons i s ih => simp [evR, ih]

theorem evR_reverse (ρ : Valn) (s : Shape) : evR ρ s.reverse = (evS ρ s).reverse := by
  induction s with
  | nil => rfl
  | cons i s ih => simp [evR_append, evR, evS, ih]

/-- `Bcast Φ a b r`: given Φ, reversed shapes a and b broadcast to r. A list variable
broadcasts with itself, or with 1s that it and what's left are provably as many as. -/
inductive Bcast (Φ : List Fact) : Shape → Shape → Shape → Prop
  | nilL {b} : Bcast Φ [] b b
  | nilR {a} : Bcast Φ a [] a
  | dim {x y d a b r} :
      semantic.proves Φ (.or (.eq x y) (.or (.eq x (.lit 1)) (.eq y (.lit 1)))) →
      semantic.proves Φ (.imp (.eq x (.lit 1)) (.eq d y)) →
      semantic.proves Φ (.imp (.not (.eq x (.lit 1))) (.eq d x)) →
      Bcast Φ a b r → Bcast Φ (.dim x :: a) (.dim y :: b) (.dim d :: r)
  | same {A a b r} : Bcast Φ a b r → Bcast Φ (.lst A :: a) (.lst A :: b) (.lst A :: r)
  | onesR {a : Shape} {es : List Dim} :
      (∀ e ∈ es, semantic.proves Φ (.eq e (.lit 1))) →
      semantic.proves Φ (.le (.lit es.length) (rankE a)) → Bcast Φ a (es.map .dim) a
  | onesL {b : Shape} {es : List Dim} :
      (∀ e ∈ es, semantic.proves Φ (.eq e (.lit 1))) →
      semantic.proves Φ (.le (.lit es.length) (rankE b)) → Bcast Φ (es.map .dim) b b

theorem bcast_self_append (l : List Int) {a b r} (h : bcast a b = some r) :
    bcast (l ++ a) (l ++ b) = some (l ++ r) := by
  induction l with
  | nil => exact h
  | cons x l ih => simp [bcast, ih]

theorem bcast_onesR (a : List Int) (n : Nat) (h : n ≤ a.length) :
    bcast a (List.replicate n 1) = some a := by
  induction a generalizing n with
  | nil => simp at h; subst h; rfl
  | cons x a ih =>
    cases n with
    | zero => simp [bcast]
    | succ n =>
      simp only [List.length_cons] at h
      simp only [List.replicate_succ, bcast, ih n (by omega)]
      by_cases hx : x = 1 <;> simp [hx]

theorem bcast_onesL (b : List Int) (n : Nat) (h : n ≤ b.length) :
    bcast (List.replicate n 1) b = some b := by
  induction b generalizing n with
  | nil => simp at h; subst h; rfl
  | cons x b ih =>
    cases n with
    | zero => simp [bcast]
    | succ n =>
      simp only [List.length_cons] at h
      simp [List.replicate_succ, bcast, ih n (by omega)]

theorem evR_ones {ρ : Valn} {es : List Dim} (h : ∀ e ∈ es, e.ev ρ = 1) :
    evR ρ (es.map .dim) = List.replicate es.length 1 := by
  induction es with
  | nil => rfl
  | cons e es ih =>
    simp [evR, Item.ev, h e (.head _), ih fun e he => h e (.tail _ he), List.replicate_succ]

theorem evR_length (ρ : Valn) (s : Shape) : (evR ρ s).length = (evS ρ s).length := by
  induction s with
  | nil => rfl
  | cons i s ih => simp [evR, evS, ih]

/-- A broadcast that's worked out symbolically is the run-time one. -/
theorem Bcast.sound {Φ a b r} (h : Bcast Φ a b r) {ρ : Valn} (hΦ : ∀ φ ∈ Φ, φ.holds ρ) :
    bcast (evR ρ a) (evR ρ b) = some (evR ρ r) := by
  induction h with
  | nilL => simp [evR, bcast]
  | nilR => simp only [evR]; cases evR ρ _ <;> rfl
  | dim h₁ h₂ h₃ _ ih =>
    have h₁ := h₁ ρ hΦ
    have h₂ := h₂ ρ hΦ
    have h₃ := h₃ ρ hΦ
    simp only [Fact.holds, Dim.ev] at h₁ h₂ h₃
    simp only [evR, Item.ev, List.reverse_cons, List.reverse_nil, List.nil_append,
      List.cons_append, bcast, ih]
    split
    · rename_i hx; simp [h₂ hx]
    · rename_i hx
      have : Dim.ev ρ _ = 1 ∨ _ = _ := h₁.elim .inr fun h => .inl (h.resolve_left hx)
      rw [ite_eq_left this]; simp [h₃ hx]
  | same _ ih => simp only [evR]; exact bcast_self_append _ ih
  | @onesR a es h₁ h₂ =>
    have h₂ := h₂ ρ hΦ
    simp only [Fact.holds, Dim.ev, rankE_ev] at h₂
    rw [evR_ones fun e he => h₁ e he ρ hΦ]
    exact bcast_onesR _ _ (by rw [evR_length]; omega)
  | @onesL b es h₁ h₂ =>
    have h₂ := h₂ ρ hΦ
    simp only [Fact.holds, Dim.ev, rankE_ev] at h₂
    rw [evR_ones fun e he => h₁ e he ρ hΦ]
    exact bcast_onesL _ _ (by rw [evR_length]; omega)

end ShapeCalculus
