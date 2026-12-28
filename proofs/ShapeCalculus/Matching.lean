import ShapeCalculus.Typing

/-!
# Matching parameters against arguments

The thesis's judgements for dimensions, parameters and applications, corrected,
as a function that returns every way to match: an argument's shape may have list
variables, a spread may be repeated, and a choice of split is undone if a later
dim or parameter doesn't match it. `call_matched` is the calculus's call rule
with σ found this way.
-/

namespace ShapeCalculus

/-- What the signature's variables are bound to so far: the thesis's Γ and Σ. -/
structure Binds where
  d : Nat → Option Dim
  l : Nat → Option Shape

/-- As a substitution. What isn't bound doesn't matter. -/
def Binds.total (β : Binds) : Subst :=
  ⟨fun x => (β.d x).getD (.lit 0), fun A => (β.l A).getD []⟩

def Binds.setD (β : Binds) (x : Nat) (e : Dim) : Binds := { β with d := upd β.d x e }
def Binds.setL (β : Binds) (A : Nat) (s : Shape) : Binds := { β with l := upd β.l A s }

def Dim.bound (β : Binds) : Dim → Bool
  | var x => (β.d x).isSome
  | lit _ => true
  | bin _ a b => a.bound β && b.bound β
  | prod A | rank A => (β.l A).isSome

def boundS (β : Binds) : Shape → Bool
  | [] => true
  | .dim e :: s => e.bound β && boundS β s
  | .lst A :: s => (β.l A).isSome && boundS β s

def Ty.bound (β : Binds) : Ty → Bool
  | arr s | shp s => boundS β s
  | int e => e.bound β
  | intU | unit => true
  | pair a b => a.bound β && b.bound β
  | opt a => a.bound β
  | list e s => e.bound β && boundS β s

section
variable (pr : Fact → Bool)

/-- What's left of s once a prefix that's provably t is taken off. A list variable
is only known to equal itself. -/
def strip : Shape → Shape → Option Shape
  | [], s => some s
  | .dim a :: t, .dim b :: s => if pr (.eq a b) then strip t s else none
  | .lst A :: t, .lst B :: s => if A = B then strip t s else none
  | _, _ => none

def splits : Shape → List (Shape × Shape)
  | [] => [([], [])]
  | i :: s => ([], i :: s) :: (splits s).map fun p => (i :: p.1, p.2)

/-- `matchS β p s`: every way to extend β so that the pattern p is the shape s. -/
def matchS (β : Binds) : Shape → Shape → List Binds
  | [], [] => [β]
  | [], _ :: _ => []
  | .dim e :: p, s =>
    if e.bound β then
      match strip pr [.dim (e.sub β.total)] s with
      | some s' => matchS β p s'
      | none => []
    else
      match e, s with
      | .var x, .dim a :: s' => matchS (β.setD x a) p s'
      | _, _ => []
  | .lst A :: p, s =>
    match β.l A with
    | some t =>
      match strip pr t s with
      | some s' => matchS β p s'
      | none => []
    | none => (splits s).flatMap fun ab => matchS (β.setL A ab.1) p ab.2

/-- A parameter's type p against an argument's. -/
def matchTy (β : Binds) : Ty → Ty → List Binds
  | .arr p, .arr s => matchS pr β p s
  | .shp p, .shp s => matchS pr β p s
  | .int p, .int e => matchS pr β [.dim p] [.dim e]
  | .intU, .int _ => [β]
  | .intU, .intU => [β]
  | .list n p, .list e s => matchS pr β (.dim n :: p) (.dim e :: s)
  | _, _ => []

def matchArgs (β : Binds) : List Ty → List Ty → List Binds
  | [], [] => [β]
  | p :: ps, τ :: τs => (matchTy pr β p τ).flatMap fun β' => matchArgs β' ps τs
  | _, _ => []

end

/-! ## Bindings only grow -/

structure Binds.Sub (β β' : Binds) : Prop where
  d : ∀ {x e}, β.d x = some e → β'.d x = some e
  l : ∀ {A s}, β.l A = some s → β'.l A = some s

theorem Binds.Sub.refl (β : Binds) : β.Sub β := ⟨id, id⟩
theorem Binds.Sub.trans {a b c : Binds} (h : a.Sub b) (h' : b.Sub c) : a.Sub c :=
  ⟨fun hx => h'.d (h.d hx), fun hx => h'.l (h.l hx)⟩

theorem Binds.sub_setD {β : Binds} {x e} (h : β.d x = none) : β.Sub (β.setD x e) := by
  refine ⟨fun {y e'} hy => ?_, id⟩
  have : y ≠ x := by rintro rfl; simp [h] at hy
  simp [setD, upd, this, hy]

theorem Binds.sub_setL {β : Binds} {A s} (h : β.l A = none) : β.Sub (β.setL A s) := by
  refine ⟨id, fun {B t} hB => ?_⟩
  have : B ≠ A := by rintro rfl; simp [h] at hB
  simp [setL, upd, this, hB]

theorem Dim.bound_mono {β β' : Binds} (h : β.Sub β') {e : Dim} (hb : e.bound β = true) :
    e.bound β' = true ∧ e.sub β.total = e.sub β'.total := by
  induction e with
  | var x =>
    obtain ⟨a, ha⟩ := Option.isSome_iff_exists.1 hb
    simp [Dim.bound, Dim.sub, Binds.total, ha, h.d ha]
  | lit k => exact ⟨rfl, rfl⟩
  | bin o a b iha ihb =>
    simp only [Dim.bound, Bool.and_eq_true] at hb
    simp [Dim.bound, Dim.sub, iha hb.1, ihb hb.2]
  | prod A | rank A =>
    obtain ⟨a, ha⟩ := Option.isSome_iff_exists.1 hb
    simp [Dim.bound, Dim.sub, Binds.total, ha, h.l ha]

theorem boundS_mono {β β' : Binds} (h : β.Sub β') {s : Shape} (hb : boundS β s = true) :
    boundS β' s = true ∧ subS β.total s = subS β'.total s := by
  induction s with
  | nil => exact ⟨rfl, rfl⟩
  | cons i s ih =>
    cases i with
    | dim e =>
      simp only [boundS, Bool.and_eq_true] at hb
      have h₁ := Dim.bound_mono h hb.1
      have h₂ := ih hb.2
      simp [boundS, subS, Item.sub, h₁.1, h₂.1, h₁.2, h₂.2]
    | lst A =>
      simp only [boundS, Bool.and_eq_true] at hb
      obtain ⟨a, ha⟩ := Option.isSome_iff_exists.1 hb.1
      have h₂ := ih hb.2
      simp [boundS, subS, Item.sub, Binds.total, ha, h.l ha, h₂.1]
      exact h₂.2

theorem Ty.bound_mono {β β' : Binds} (h : β.Sub β') {τ : Ty} (hb : τ.bound β = true) :
    τ.bound β' = true ∧ τ.sub β.total = τ.sub β'.total := by
  induction τ with
  | arr s | shp s => have := boundS_mono h hb; simp [Ty.bound, Ty.sub, this.1, this.2]
  | int e => have := Dim.bound_mono h hb; simp [Ty.bound, Ty.sub, this.1, this.2]
  | intU | unit => exact ⟨rfl, rfl⟩
  | pair a b iha ihb =>
    simp only [Ty.bound, Bool.and_eq_true] at hb
    simp [Ty.bound, Ty.sub, (iha hb.1).1, (ihb hb.2).1, (iha hb.1).2, (ihb hb.2).2]
  | opt a ih => simp [Ty.bound, Ty.sub, (ih hb).1, (ih hb).2]
  | list e s =>
    simp only [Ty.bound, Bool.and_eq_true] at hb
    have h₁ := Dim.bound_mono h hb.1
    have h₂ := boundS_mono h hb.2
    simp [Ty.bound, Ty.sub, h₁.1, h₁.2, h₂.1, h₂.2]

/-! ## Soundness of matching -/

/-- The solver, asked under fixed facts Φ. -/
def ProverFor (Φ : List Fact) (pr : Fact → Bool) : Prop :=
  ∀ φ, pr φ = true → semantic.proves Φ φ

section
variable {Φ : List Fact} {pr : Fact → Bool} (hpr : ProverFor Φ pr)
include hpr

theorem strip_sound {ρ} (hΦ : ∀ φ ∈ Φ, φ.holds ρ) {t s r} (h : strip pr t s = some r) :
    evS ρ s = evS ρ t ++ evS ρ r := by
  fun_induction strip pr t s with
  | case1 s => simp at h; subst h; rfl
  | case2 a t b s hp ih =>
    have : a.ev ρ = b.ev ρ := hpr _ hp ρ hΦ
    simp [evS, Item.ev, this, ih h]
  | case4 t A s ih => simp [evS, ih h]
  | _ => simp at h

omit hpr in
theorem splits_append {s : Shape} {p} (h : p ∈ splits s) : s = p.1 ++ p.2 := by
  induction s generalizing p with
  | nil => simp [splits] at h; subst h; rfl
  | cons i s ih =>
    simp only [splits, List.mem_cons, List.mem_map] at h
    rcases h with rfl | ⟨q, hq, rfl⟩
    · rfl
    · simp [← ih hq]

/-- Any match that's found is one: the argument is the pattern, with what its
variables were bound to. -/
theorem matchS_sound {p s : Shape} {β β'} (h : β' ∈ matchS pr β p s) :
    β.Sub β' ∧ boundS β' p = true ∧
    ∀ ρ, (∀ φ ∈ Φ, φ.holds ρ) → evS ρ s = evS ρ (subS β'.total p) := by
  induction p generalizing s β with
  | nil =>
    cases s <;> simp [matchS] at h
    subst h; exact ⟨.refl _, rfl, fun _ _ => rfl⟩
  | cons i p ih =>
    cases i with
    | dim e =>
      simp only [matchS] at h
      split at h
      · rename_i hb
        split at h
        · rename_i s' hs
          obtain ⟨h₁, h₂, h₃⟩ := ih h
          have he := Dim.bound_mono h₁ hb
          refine ⟨h₁, by simp [boundS, he.1, h₂], fun ρ hΦ => ?_⟩
          rw [strip_sound hpr hΦ hs, h₃ ρ hΦ]
          simp [subS, Item.sub, evS, he.2]
        · simp at h
      · rename_i hb
        split at h
        · rename_i x a s'
          have hx : β.d x = none := by simpa [Dim.bound] using hb
          obtain ⟨h₁, h₂, h₃⟩ := ih h
          have hx' : β'.d x = some a := h₁.d (by simp [Binds.setD, upd])
          refine ⟨(Binds.sub_setD hx).trans h₁, by simp [boundS, Dim.bound, hx', h₂],
            fun ρ hΦ => ?_⟩
          simp [evS, subS, Item.sub, Dim.sub, Binds.total, hx', h₃ ρ hΦ]
        · simp at h
    | lst A =>
      simp only [matchS] at h
      split at h
      · rename_i t ht
        split at h
        · rename_i s' hs
          obtain ⟨h₁, h₂, h₃⟩ := ih h
          have ht' := h₁.l ht
          refine ⟨h₁, by simp [boundS, ht', h₂], fun ρ hΦ => ?_⟩
          rw [strip_sound hpr hΦ hs, h₃ ρ hΦ]
          simp [subS, Item.sub, Binds.total, ht', evS_append]
        · simp at h
      · rename_i hA
        obtain ⟨⟨a, b⟩, hab, h⟩ := List.mem_flatMap.1 h
        obtain ⟨h₁, h₂, h₃⟩ := ih h
        have hA' : β'.l A = some a := h₁.l (by simp [Binds.setL, upd])
        refine ⟨(Binds.sub_setL hA).trans h₁, by simp [boundS, hA', h₂], fun ρ hΦ => ?_⟩
        rw [splits_append hab, evS_append]
        simp only at h₃ ⊢
        rw [h₃ ρ hΦ]
        simp [subS, Item.sub, Binds.total, hA', evS_append]

theorem matchTy_sound {p τ : Ty} {β β'} (h : β' ∈ matchTy pr β p τ) :
    β.Sub β' ∧ p.bound β' = true ∧ Le semantic Φ τ (p.sub β'.total) := by
  unfold matchTy at h
  split at h
  · obtain ⟨h₁, h₂, h₃⟩ := matchS_sound hpr h; exact ⟨h₁, h₂, .arr h₃⟩
  · obtain ⟨h₁, h₂, h₃⟩ := matchS_sound hpr h; exact ⟨h₁, h₂, .shp h₃⟩
  · obtain ⟨h₁, h₂, h₃⟩ := matchS_sound hpr h
    refine ⟨h₁, by simpa [boundS, Ty.bound] using h₂, .int fun ρ hΦ => ?_⟩
    simpa [Fact.holds, evS, subS, Item.sub, Item.ev] using h₃ ρ hΦ
  · simp at h; subst h; exact ⟨.refl _, rfl, .intU⟩
  · simp at h; subst h; exact ⟨.refl _, rfl, .intUU⟩
  · obtain ⟨h₁, h₂, h₃⟩ := matchS_sound hpr h
    have h₃ : ∀ ρ, (∀ φ ∈ Φ, φ.holds ρ) → _ ∧ _ := fun ρ hΦ => by
      simpa [evS, subS, Item.sub, Item.ev] using h₃ ρ hΦ
    exact ⟨h₁, h₂, .list (fun ρ hΦ => (h₃ ρ hΦ).1) fun ρ hΦ => (h₃ ρ hΦ).2⟩
  · simp at h

theorem matchArgs_sound {ps τs : List Ty} {β β'} (h : β' ∈ matchArgs pr β ps τs) :
    β.Sub β' ∧ All2 (fun τ p => Le semantic Φ τ (Ty.sub β'.total p)) τs ps := by
  induction ps generalizing τs β with
  | nil => cases τs <;> simp [matchArgs] at h; subst h; exact ⟨.refl _, .nil⟩
  | cons p ps ih =>
    cases τs with
    | nil => simp [matchArgs] at h
    | cons τ τs =>
      obtain ⟨β₁, h₁, h₂⟩ := List.mem_flatMap.1 h
      obtain ⟨s₁, b₁, l₁⟩ := matchTy_sound hpr h₁
      obtain ⟨s₂, l₂⟩ := ih h₂
      exact ⟨s₁.trans s₂, .cons (by rw [← (Ty.bound_mono s₂ b₁).2]; exact l₁) l₂⟩

end

/-! ## Scoping: matching binds variables to parts of the arguments -/

def Binds.scoped (β : Binds) (n : Nat) : Prop :=
  (∀ x e, β.d x = some e → e.scoped n) ∧ ∀ A s, β.l A = some s → scopedS n s

theorem scopedS_append {n} {s t : Shape} :
    scopedS n (s ++ t) ↔ scopedS n s ∧ scopedS n t := by
  induction s with
  | nil => simp [scopedS]
  | cons i s ih => cases i <;> simp [scopedS, ih, and_assoc]

theorem Binds.scoped_setD {β : Binds} {n x e} (h : β.scoped n) (he : e.scoped n) :
    (β.setD x e).scoped n := by
  refine ⟨fun y e' hy => ?_, h.2⟩
  simp only [setD, upd] at hy
  split at hy
  · simp at hy; subst hy; exact he
  · exact h.1 y e' hy

theorem Binds.scoped_setL {β : Binds} {n A s} (h : β.scoped n) (hs : scopedS n s) :
    (β.setL A s).scoped n := by
  refine ⟨h.1, fun B t hB => ?_⟩
  simp only [setL, upd] at hB
  split at hB
  · simp at hB; subst hB; exact hs
  · exact h.2 B t hB

theorem strip_scoped {pr n t s r} (h : strip pr t s = some r) (hs : scopedS n s) :
    scopedS n r := by
  fun_induction strip pr t s with
  | case1 s => simp at h; subst h; exact hs
  | case2 a t b s hp ih => exact ih h hs.2
  | case4 t A s ih => exact ih h hs.2
  | _ => simp at h

theorem matchS_scoped {pr n} {p s : Shape} {β β'} (h : β' ∈ matchS pr β p s)
    (hβ : β.scoped n) (hs : scopedS n s) : β'.scoped n := by
  induction p generalizing s β with
  | nil => cases s <;> simp [matchS] at h; subst h; exact hβ
  | cons i p ih =>
    cases i with
    | dim e =>
      simp only [matchS] at h
      split at h
      · split at h
        · rename_i hr; exact ih h hβ (strip_scoped hr hs)
        · simp at h
      · split at h
        · exact ih h (Binds.scoped_setD hβ hs.1) hs.2
        · simp at h
    | lst A =>
      simp only [matchS] at h
      split at h
      · split at h
        · rename_i hr; exact ih h hβ (strip_scoped hr hs)
        · simp at h
      · obtain ⟨⟨a, b⟩, hab, h⟩ := List.mem_flatMap.1 h
        rw [splits_append hab, scopedS_append] at hs
        exact ih h (Binds.scoped_setL hβ hs.1) hs.2

theorem matchArgs_scoped {pr n} {ps τs : List Ty} {β β'} (h : β' ∈ matchArgs pr β ps τs)
    (hβ : β.scoped n) (hτ : ∀ τ ∈ τs, τ.scoped n) : β'.scoped n := by
  induction ps generalizing τs β with
  | nil => cases τs <;> simp [matchArgs] at h; subst h; exact hβ
  | cons p ps ih =>
    cases τs with
    | nil => simp [matchArgs] at h
    | cons τ τs =>
      obtain ⟨β₁, h₁, h₂⟩ := List.mem_flatMap.1 h
      refine ih h₂ ?_ fun τ' h' => hτ τ' (.tail _ h')
      have hτ := hτ τ (.head _)
      unfold matchTy at h₁
      split at h₁
      · exact matchS_scoped h₁ hβ hτ
      · exact matchS_scoped h₁ hβ hτ
      · exact matchS_scoped h₁ hβ ⟨hτ, trivial⟩
      · simp at h₁; subst h₁; exact hβ
      · simp at h₁; subst h₁; exact hβ
      · exact matchS_scoped h₁ hβ hτ
      · simp at h₁

/-- Nothing bound yet. -/
def Binds.none : Binds := ⟨fun _ => .none, fun _ => .none⟩

/-- The call rule as an algorithm uses it: match the arguments, and prove the
requires for that match. Any β that the search returns will do, so the order in
which splits are tried, and which is taken, don't matter for soundness. -/
theorem call_matched {G : Sigs} {S : State} {Q : Post} {x f ys s τs β}
    {pr : Fact → Bool} (hpr : ProverFor S.facts pr) (hG : G f s) (hw : S.wf)
    (hb : Q.norm.b ≤ S.n) (hy : All2 (fun y τ => S.env y = some τ) ys τs)
    (hm : β ∈ matchArgs pr .none s.params τs)
    (hreq : ∀ φ ∈ s.requires, pr (φ.sub β.total) = true)
    (hgo : Goes semantic (S.after x s β.total) Q.norm) :
    Typed semantic G S (.call x f ys) Q := by
  have hτ : ∀ τ ∈ τs, τ.scoped S.n := by
    clear hm
    induction hy with
    | nil => simp
    | cons h _ ih =>
      intro τ hτ
      cases hτ with
      | head => exact hw.2 _ _ h
      | tail _ hτ => exact ih τ hτ
  have hβ := matchArgs_scoped hm (n := S.n) ⟨by simp [Binds.none], by simp [Binds.none]⟩ hτ
  refine .call hG hw ?_ hb ?_ (fun φ hφ => hpr _ (hreq φ hφ)) hgo
  · intro z _
    simp only [Binds.total]
    constructor
    · cases h : β.d z with
      | none => trivial
      | some e => exact hβ.1 z e h
    · cases h : β.l z with
      | none => trivial
      | some t => exact hβ.2 z t h
  · have := (matchArgs_sound hpr hm).2
    clear hm hreq hgo hτ
    generalize s.params = ps at this
    induction hy generalizing ps with
    | nil => cases this; exact .nil
    | cons h _ ih =>
      cases this with
      | cons hle h' => exact .cons ⟨_, h, hle⟩ (ih _ h')

end ShapeCalculus
