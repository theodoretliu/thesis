import ShapeCalculus.Typing

/-!
# Soundness

A well-typed program, called with arguments that a signature accepts, never
reaches `err`, and what it returns is in the signature's return type.

The proof is by step-indexing. `Safe P R k c` says that c can't go wrong in k
steps, and that it returns only what R allows. A typed command is safe with any
stack that's safe for each way out of it (`Accepts`).
-/

namespace ShapeCalculus

/-! ## States and valuations -/

/-- The locals η are ones that S describes, when its variables have ρ's values. -/
def State.sat (S : State) (ρ : Valn) (η : Env) : Prop :=
  (∀ φ ∈ S.facts, φ.holds ρ) ∧
  ∀ x τ, S.env x = some τ → ∃ v, η x = some v ∧ τ.has ρ v

theorem upd_some {α : Type} {η : Nat → Option α} {x y : Nat} {v w : α}
    (h : upd η x v y = some w) : (y = x ∧ v = w) ∨ (y ≠ x ∧ η y = some w) := by
  unfold upd at h
  split at h
  · exact .inl ⟨by assumption, by simpa using h⟩
  · exact .inr ⟨by assumption, h⟩

theorem upd_same {α : Type} (η : Nat → Option α) (x : Nat) (v : α) :
    upd η x v x = some v := by simp [upd]

theorem upd_other {α : Type} {η : Nat → Option α} {x y : Nat} {v : α} (h : y ≠ x) :
    upd η x v y = η y := by simp [upd, h]

theorem State.sat.assume {S : State} {ρ η φ} (h : S.sat ρ η) (hφ : φ.holds ρ) :
    (S.assume φ).sat ρ η := by
  refine ⟨fun ψ hψ => ?_, h.2⟩
  cases hψ with
  | head => exact hφ
  | tail _ hψ => exact h.1 ψ hψ

theorem State.sat.set {S : State} {ρ η x τ v} (h : S.sat ρ η) (hv : τ.has ρ v) :
    (S.set x τ).sat ρ (upd η x v) := by
  refine ⟨h.1, fun y τ' hy => ?_⟩
  rcases upd_some hy with ⟨rfl, rfl⟩ | ⟨hne, hy⟩
  · exact ⟨v, upd_same .., hv⟩
  · obtain ⟨w, hw, hh⟩ := h.2 y τ' hy
    exact ⟨w, by rw [upd_other hne, hw], hh⟩

theorem State.sat_sub {S : State} {σ : Subst} {ρ η} :
    (S.sub σ).sat ρ η ↔ S.sat (ρ.comp σ) η := by
  constructor
  · intro h
    refine ⟨fun φ hφ => (Fact.sub_holds ..).1 (h.1 _ (List.mem_map_of_mem hφ)),
      fun x τ hx => ?_⟩
    obtain ⟨v, hv, hh⟩ := h.2 x (τ.sub σ) (by simp [State.sub, hx])
    exact ⟨v, hv, (Ty.sub_has ..).1 hh⟩
  · intro h
    refine ⟨fun φ hφ => ?_, fun x τ hx => ?_⟩
    · obtain ⟨ψ, hψ, rfl⟩ := List.mem_map.1 hφ
      exact (Fact.sub_holds ..).2 (h.1 ψ hψ)
    · simp only [State.sub, Option.map_eq_some_iff] at hx
      obtain ⟨τ', hτ', rfl⟩ := hx
      obtain ⟨v, hv, hh⟩ := h.2 x τ' hτ'
      exact ⟨v, hv, (Ty.sub_has ..).2 hh⟩

theorem State.sat.agree {S : State} (hw : S.wf) {ρ ρ' η} (ha : Agree S.n ρ ρ')
    (h : S.sat ρ η) : S.sat ρ' η := by
  refine ⟨fun φ hφ => (Fact.agree ha (hw.1 φ hφ)).1 (h.1 φ hφ), fun x τ hx => ?_⟩
  obtain ⟨v, hv, hh⟩ := h.2 x τ hx
  exact ⟨v, hv, (Ty.agree ha (hw.2 x τ hx) v).1 hh⟩

/-! ## Soundness of inclusion, tests and right-hand sides -/

theorem Le.sound {O : Oracle} {Φ ρ} (hΦ : ∀ φ ∈ Φ, φ.holds ρ) {τ τ'} (h : Le O Φ τ τ')
    {v : Value} (hv : τ.has ρ v) : τ'.has ρ v := by
  induction h generalizing v with
  | arr h => cases v <;> simp_all [Ty.has]; exact (O.sound h ρ hΦ).symm.trans hv
  | shp h => cases v <;> simp_all [Ty.has]; exact (O.sound h ρ hΦ).symm.trans hv
  | int h => cases v <;> simp_all [Ty.has]; exact (O.sound h ρ hΦ).symm.trans hv
  | intU | intUU => cases v <;> simp_all [Ty.has]
  | unit => exact hv
  | pair _ _ iha ihb =>
    cases v <;> simp only [Ty.has] at *
    exact ⟨iha hv.1, ihb hv.2⟩
  | some _ ih => exact .inr (ih hv)
  | none => cases v <;> simp_all [Ty.has]
  | opt _ ih =>
    rcases hv with rfl | hv
    · exact .inl rfl
    · exact .inr (ih hv)
  | list h₁ h₂ =>
    cases v <;> simp only [Ty.has] at *
    exact ⟨(O.sound h₁ ρ hΦ).symm.trans hv.1,
      fun l hl => (O.sound h₂ ρ hΦ).symm.trans (hv.2 l hl)⟩
  | nil h₁ h₂ =>
    cases v <;> simp only [Ty.has] at *
    rename_i ls
    have h₁ := O.sound h₁ ρ hΦ
    have h₂ := O.sound h₂ ρ hΦ
    simp only [Fact.holds, Dim.ev] at h₁ h₂
    have h0 : ls = [] := by
      have := hv.1
      exact List.length_eq_zero_iff.1 (by omega)
    subst h0
    exact ⟨by simpa using h₂, by simp⟩

theorem cmp_sound {S : State} {ρ η} (h : S.sat ρ η) {y z f g φ}
    (hφ : cmpFact S.env y z g = some φ)
    (hfg : ∀ a b, (g a b).holds ρ ↔ f (a.ev ρ) (b.ev ρ) = true) :
    ∃ t, cmpInts η y z f = some t ∧ (t = true ↔ φ.holds ρ) := by
  unfold cmpFact at hφ
  split at hφ
  · rename_i a b hy hz
    obtain ⟨v, hv, hv'⟩ := h.2 _ _ hy
    obtain ⟨w, hw, hw'⟩ := h.2 _ _ hz
    cases v <;> simp only [Ty.has] at hv'
    cases w <;> simp only [Ty.has] at hw'
    simp only [Option.some.injEq] at hφ
    subst hφ
    exact ⟨f (a.ev ρ) (b.ev ρ), by simp [cmpInts, hv, hw, hv', hw'], (hfg a b).symm⟩
  · exact absurd hφ (by simp)

/-- A test doesn't go wrong, and comes out true exactly where its fact holds. -/
theorem Test.sound {S : State} {ρ η} (h : S.sat ρ η) (b : Test) {φ}
    (hφ : b.fact S.env = some φ) : ∃ t, b.ev η = some t ∧ (t = true ↔ φ.holds ρ) := by
  induction b generalizing φ with
  | le y z => exact cmp_sound h hφ (by simp [Fact.holds])
  | lt y z => exact cmp_sound h hφ (by simp [Fact.holds])
  | eq y z => exact cmp_sound h hφ (by simp [Fact.holds])
  | not b ih =>
    simp only [Test.fact, Option.map_eq_some_iff] at hφ
    obtain ⟨ψ, hψ, rfl⟩ := hφ
    obtain ⟨t, ht, hh⟩ := ih hψ
    refine ⟨!t, by simp [Test.ev, ht], ?_⟩
    simp only [Fact.holds, ← hh]; cases t <;> simp
  | and a b iha ihb =>
    simp only [Test.fact] at hφ
    unfold bothF at hφ
    split at hφ
    · rename_i α β hα hβ
      obtain ⟨t, ht, hh⟩ := iha hα
      obtain ⟨u, hu, hh'⟩ := ihb hβ
      simp only [Option.some.injEq] at hφ; subst hφ
      refine ⟨t && u, by simp [Test.ev, both, ht, hu], ?_⟩
      simp only [Fact.holds, ← hh, ← hh']; simp
    · exact absurd hφ (by simp)
  | or a b iha ihb =>
    simp only [Test.fact] at hφ
    unfold bothF at hφ
    split at hφ
    · rename_i α β hα hβ
      obtain ⟨t, ht, hh⟩ := iha hα
      obtain ⟨u, hu, hh'⟩ := ihb hβ
      simp only [Option.some.injEq] at hφ; subst hφ
      refine ⟨t || u, by simp [Test.ev, both, ht, hu], ?_⟩
      simp only [Fact.holds, ← hh, ← hh']; simp
    · exact absurd hφ (by simp)

theorem Rhs.sound {S : State} {ρ η} (h : S.sat ρ η) {r : Rhs} {τ}
    (hr : r.ty S.env = some τ) : ∃ v, r.ev η = some v ∧ τ.has ρ v := by
  cases r with
  | var y => exact h.2 _ _ hr
  | lit k => simp only [Rhs.ty, Option.some.injEq] at hr; subst hr; exact ⟨_, rfl, rfl⟩
  | unit => simp only [Rhs.ty, Option.some.injEq] at hr; subst hr; exact ⟨_, rfl, trivial⟩
  | pair y z =>
    simp only [Rhs.ty] at hr
    split at hr
    · rename_i a b hy hz
      obtain ⟨v, hv, hv'⟩ := h.2 _ _ hy
      obtain ⟨w, hw, hw'⟩ := h.2 _ _ hz
      simp only [Option.some.injEq] at hr; subst hr
      exact ⟨.pair v w, by simp [Rhs.ev, hv, hw], hv', hw'⟩
    · exact absurd hr (by simp)
  | fst y =>
    simp only [Rhs.ty] at hr
    split at hr
    · rename_i a b hy
      obtain ⟨v, hv, hv'⟩ := h.2 _ _ hy
      cases v <;> simp only [Ty.has] at hv'
      simp only [Option.some.injEq] at hr; subst hr
      exact ⟨_, by simp only [Rhs.ev, hv], hv'.1⟩
    · exact absurd hr (by simp)
  | snd y =>
    simp only [Rhs.ty] at hr
    split at hr
    · rename_i a b hy
      obtain ⟨v, hv, hv'⟩ := h.2 _ _ hy
      cases v <;> simp only [Ty.has] at hv'
      simp only [Option.some.injEq] at hr; subst hr
      exact ⟨_, by simp only [Rhs.ev, hv], hv'.2⟩
    · exact absurd hr (by simp)

theorem Known.sound {ρ τ φ} (h : Known τ φ) {v} (hv : τ.has ρ v) : φ.holds ρ := by
  induction h generalizing v with
  | arr =>
    cases v <;> simp only [Ty.has] at hv
    simp only [Fact.holds, hv, nats]
    intro x hx
    obtain ⟨n, _, rfl⟩ := List.mem_map.1 hx
    exact Int.natCast_nonneg n
  | len =>
    cases v <;> simp only [Ty.has] at hv
    simp only [Fact.holds, Dim.ev, hv.1]; omega
  | fst _ ih => cases v <;> simp only [Ty.has] at hv; exact ih hv.1
  | snd _ ih => cases v <;> simp only [Ty.has] at hv; exact ih hv.2

/-! ## Safety -/

/-- c doesn't go wrong in k steps, isn't stuck, and returns only what R allows. -/
def Safe (P : Program) (R : Value → Prop) : Nat → Cfg → Prop
  | 0, _ => True
  | _ + 1, .err => False
  | _ + 1, .halt => True
  | _ + 1, .fin v => R v
  | k + 1, c => (∃ c', Step P c c') ∧ ∀ c', Step P c c' → Safe P R k c'

theorem Safe.of_step {P R k c} (hf : ¬ c.final)
    (h : ∀ c', Step P c c' → Safe P R k c') : Safe P R (k + 1) c := by
  have hp := (progress P c).resolve_left hf
  cases c <;> first | exact ⟨hp, h⟩ | exact absurd trivial hf

theorem Safe.pred {P R} : ∀ {k c}, Safe P R (k + 1) c → Safe P R k c
  | 0, _, _ => trivial
  | _ + 1, .err, h => h.elim
  | _ + 1, .halt, _ => trivial
  | _ + 1, .fin _, h => h
  | _ + 1, .run .., h => ⟨h.1, fun _ hs => Safe.pred (h.2 _ hs)⟩
  | _ + 1, .iter .., h => ⟨h.1, fun _ hs => Safe.pred (h.2 _ hs)⟩
  | _ + 1, .retv .., h => ⟨h.1, fun _ hs => Safe.pred (h.2 _ hs)⟩

/-- The locals η are ones the exit describes, for some values of its own
variables: those in scope outside keep ρ's. -/
def Exit.sat (X : Exit) (ρ : Valn) (η : Env) : Prop :=
  ∃ ρ', Agree X.b ρ ρ' ∧ X.st.sat ρ' η

theorem Exit.sat.agree {X : Exit} {ρ ρ' η} (h : X.sat ρ' η) (ha : Agree X.b ρ ρ') :
    X.sat ρ η := by
  obtain ⟨ρ'', h₁, h₂⟩ := h
  exact ⟨ρ'', ha.trans h₁, h₂⟩

theorem Goes.sound {O S X} (h : Goes O S X) {ρ η} (hs : S.sat ρ η) : X.sat ρ η := by
  obtain ⟨θ, hθ, hf, he⟩ := h
  refine ⟨ρ.comp θ, fun x hx => ?_, fun φ hφ => ?_, fun x τ hx => ?_⟩
  · simp [Valn.comp, hθ x hx, Dim.ev, evS, Item.ev]
  · exact (Fact.sub_holds ..).1 (O.sound (hf φ hφ) ρ hs.1)
  · obtain ⟨τ', hτ', hle⟩ := he x τ hx
    obtain ⟨v, hv, hh⟩ := hs.2 x τ' hτ'
    exact ⟨v, hv, (Ty.sub_has ..).1 (hle.sound hs.1 hh)⟩

/-- The stack K is safe, for k steps, at each way out that Q describes. -/
structure Accepts (P : Program) (R : Value → Prop) (k : Nat) (Q : Post) (ρ : Valn)
    (K : Stack) : Prop where
  norm : ∀ j, j ≤ k → ∀ η, Q.norm.sat ρ η → Safe P R j (.run .skip η K)
  brk : ∀ j, j ≤ k → ∀ η, Q.brk.sat ρ η → Safe P R j (.run .brk η K)
  cont : ∀ j, j ≤ k → ∀ η, Q.cont.sat ρ η → Safe P R j (.run .cont η K)
  ret : ∀ j, j ≤ k → ∀ v, Q.ret.sat ρ (upd (fun _ => none) 0 v) →
    Safe P R j (.retv v K)

theorem Accepts.mono {P R j k Q ρ K} (h : Accepts P R k Q ρ K) (hj : j ≤ k) :
    Accepts P R j Q ρ K :=
  ⟨fun i hi => h.norm i (by omega), fun i hi => h.brk i (by omega),
   fun i hi => h.cont i (by omega), fun i hi => h.ret i (by omega)⟩

theorem Accepts.agree {P R k Q ρ ρ' K n} (h : Accepts P R k Q ρ K) (hQ : Q.within n)
    (ha : Agree n ρ ρ') : Accepts P R k Q ρ' K :=
  ⟨fun i hi η hs => h.norm i hi η (hs.agree (ha.mono hQ.1)),
   fun i hi η hs => h.brk i hi η (hs.agree (ha.mono hQ.2.1)),
   fun i hi η hs => h.cont i hi η (hs.agree (ha.mono hQ.2.2.1)),
   fun i hi v hs => h.ret i hi v (hs.agree (ha.mono hQ.2.2.2))⟩

/-- f's body is safe for k steps wherever one of its signatures lets it be called. -/
def FunsSafe (P : Program) (G : Sigs) (R : Value → Prop) (k : Nat) : Prop :=
  ∀ f s c, G f s → P.fn f = some c → ∀ ρ vs K,
    All2 (fun v τ => Ty.has ρ τ v) vs s.params → (∀ φ ∈ s.requires, φ.holds ρ) →
    (∀ j, j ≤ k → ∀ v ρ', Agree s.n ρ ρ' → (∀ φ ∈ s.ensures, φ.holds ρ') →
      s.ret.has ρ' v → Safe P R j (.retv v K)) →
    Safe P R k (.run c (bind vs) K)

/-! ## Calls -/

theorem args_sound {O : Oracle} {S : State} {ρ η σ} (hs : S.sat ρ η) {ys ps}
    (h : All2 (fun y p => ∃ τ, S.env y = some τ ∧ Le O S.facts τ (Ty.sub σ p)) ys ps) :
    ∃ vs, args η ys = some vs ∧ All2 (fun v τ => Ty.has (ρ.comp σ) τ v) vs ps := by
  induction h with
  | nil => exact ⟨[], rfl, .nil⟩
  | cons h _ ih =>
    obtain ⟨τ, hy, hle⟩ := h
    obtain ⟨v, hv, hh⟩ := hs.2 _ _ hy
    obtain ⟨vs, hvs, hall⟩ := ih
    exact ⟨v :: vs, by simp [args, hv, hvs], .cons ((Ty.sub_has ..).1 (hle.sound hs.1 hh)) hall⟩

/-- ρ, with ρ''s values for a signature's existential variables. -/
def Valn.extend (ρ ρ' : Valn) (m n : Nat) : Valn :=
  ⟨fun x => if x < n then ρ.d x else ρ'.d (m + (x - n)),
   fun x => if x < n then ρ.l x else ρ'.l (m + (x - n))⟩

theorem extend_agree (ρ ρ' : Valn) (m n : Nat) : Agree n ρ (ρ.extend ρ' m n) := by
  intro x hx; simp [Valn.extend, hx]

theorem comp_fresh {ρ ρ' : Valn} {σ : Subst} {m n : Nat} (hσ : σ.scoped m n)
    (ha : Agree m (ρ.comp σ) ρ') : (ρ.extend ρ' m n).comp (σ.fresh m n) = ρ' := by
  have h : ∀ x, ((ρ.extend ρ' m n).comp (σ.fresh m n)).d x = ρ'.d x ∧
      ((ρ.extend ρ' m n).comp (σ.fresh m n)).l x = ρ'.l x := by
    intro x
    by_cases hx : x < m
    · have h₁ := Dim.agree (extend_agree ρ ρ' m n) (hσ x hx).1
      have h₂ := evS_agree (extend_agree ρ ρ' m n) (hσ x hx).2
      have h₃ := ha x hx
      simp only [Valn.comp] at h₃
      simp [Valn.comp, Subst.fresh, hx, ← h₁, ← h₂, h₃]
    · have : m + (x - m) = x := by omega
      have h' : ¬ n + (x - m) < n := by omega
      simp [h', Valn.comp, Subst.fresh, hx, Dim.ev, evS, Item.ev, Valn.extend, this]
  exact Valn.ext (funext fun x => (h x).1) (funext fun x => (h x).2)

/-- After a call, the locals are what `State.after` says, whatever the callee's
existentials are. -/
theorem after_sat {S : State} {ρ η x σ} {s : Sig} {ρ' v} (hw : S.wf) (hs : S.sat ρ η)
    (hσ : σ.scoped s.n S.n) (ha : Agree s.n (ρ.comp σ) ρ')
    (he : ∀ φ ∈ s.ensures, φ.holds ρ') (hv : s.ret.has ρ' v) :
    (S.after x s σ).sat (ρ.extend ρ' s.n S.n) (upd η x v) := by
  have hf := comp_fresh hσ ha
  have hS := hs.agree hw (extend_agree ρ ρ' s.n S.n)
  refine ⟨fun φ hφ => ?_, fun y τ hy => ?_⟩
  · rcases List.mem_append.1 hφ with hφ | hφ
    · obtain ⟨ψ, hψ, rfl⟩ := List.mem_map.1 hφ
      exact (Fact.sub_holds ..).2 (by rw [hf]; exact he ψ hψ)
    · exact hS.1 φ hφ
  · rcases upd_some hy with ⟨rfl, rfl⟩ | ⟨hne, hy⟩
    · exact ⟨v, upd_same .., (Ty.sub_has ..).2 (by rw [hf]; exact hv)⟩
    · obtain ⟨w, hw', hh⟩ := hS.2 y τ hy
      exact ⟨w, by rw [upd_other hne, hw'], hh⟩

/-! ## Loops -/

theorem one_comp_agree (ρ : Valn) (i : Nat) (e : Dim) : Agree i ρ (ρ.comp (.one i e)) := by
  intro x hx
  have : x ≠ i := by omega
  simp [Valn.comp, Subst.one, this, Dim.ev, evS, Item.ev]

/-- The loop rule's induction. m is the number of iterations done, and ρi gives
the invariant's own variables their values at its start. -/
theorem iter_safe {O P R} {S : State} {Q : Post} {x c a b} {I : State} {ρ : Valn}
    {K : Stack} {k : Nat}
    (hw : ∀ ρ', Agree S.n ρ ρ' → a.ev ρ' = a.ev ρ ∧ b.ev ρ' = b.ev ρ)
    (hQ : Q.within S.n) (hK : Accepts P R k Q ρ K)
    (hbody : ∀ j, j ≤ k → ∀ ρ' η K',
      (((I.assume (.le (.lit 0) (.var S.n))).assume
        (.lt (.bin .add a (.var S.n)) b)).set x (.int (.bin .add a (.var S.n)))).sat ρ' η →
      Accepts P R j
        { norm := ⟨S.n + 1, I.sub (.one S.n (.bin .add (.var S.n) (.lit 1)))⟩
          cont := ⟨S.n + 1, I.sub (.one S.n (.bin .add (.var S.n) (.lit 1)))⟩
          brk := Q.norm
          ret := Q.ret } ρ' K' →
      Safe P R j (.run c η K'))
    (hexit : Goes O
      (((I.assume (.le (.lit 0) (.var S.n))).assume
        (.le b (.bin .add a (.var S.n)))).assume
        (.or (.eq (.var S.n) (.lit 0)) (.eq (.bin .add a (.var S.n)) b))) Q.norm) :
    ∀ j, j ≤ k → ∀ (m : Int) ρi η, 0 ≤ m → (m = 0 ∨ a.ev ρ + m ≤ b.ev ρ) →
      Agree S.n ρ ρi → ρi.d S.n = m → I.sat ρi η →
      Safe P R j (.iter x c (a.ev ρ + m) (b.ev ρ) η K) := by
  intro j
  induction j using Nat.strongRecOn with
  | ind j ih =>
    intro hj m ρi η hm hm' ha hi hI
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨hea, heb⟩ := hw ρi ha
      have h0 : (Fact.le (.lit 0) (.var S.n)).holds ρi := by
        simp only [Fact.holds, Dim.ev, hi]; exact hm
      have he : (Dim.bin .add a (.var S.n)).ev ρi = a.ev ρ + m := by
        simp [Dim.ev, Op.ap, hea, hi]
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | iterMore hlt =>
        -- what the body leaves, on falling off its end or continuing
        have hnext : ∀ i, i < j → ∀ η',
            (Exit.mk (S.n + 1) (I.sub (.one S.n (.bin .add (.var S.n) (.lit 1))))).sat ρi η' →
            Safe P R i (.iter x c (a.ev ρ + m + 1) (b.ev ρ) η' K) := by
          rintro i hi' η' ⟨ρ', ha', hs'⟩
          have hd : ρ'.d S.n = m := by rw [← (ha' S.n (Nat.lt_succ_self _)).1, hi]
          have := ih i (by omega) (by omega) (m + 1)
            (ρ'.comp (.one S.n (.bin .add (.var S.n) (.lit 1)))) η' (by omega)
            (.inr (by omega))
            ((ha.trans (ha'.mono (Nat.le_succ _))).trans (one_comp_agree _ _ _))
            (by simp [Valn.comp, Subst.one, Dim.ev, Op.ap, hd]) (State.sat_sub.1 hs')
          rwa [← Int.add_assoc] at this
        refine hbody j (by omega) ρi _ _ ?_ ?_
        · refine State.sat.set ((hI.assume h0).assume ?_) ?_
          · simp only [Fact.holds, he, heb]; exact hlt
          · simp only [Ty.has, he]
        · refine ⟨fun i hi' η' hs => ?_, fun i hi' η' hs => ?_, fun i hi' η' hs => ?_,
            fun i hi' v hs => ?_⟩
          · cases i with
            | zero => trivial
            | succ i =>
              refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
              cases hstep; exact hnext i (by omega) η' hs
          · cases i with
            | zero => trivial
            | succ i =>
              refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
              cases hstep
              exact hK.norm i (by omega) η' (hs.agree (ha.mono hQ.1))
          · cases i with
            | zero => trivial
            | succ i =>
              refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
              cases hstep; exact hnext i (by omega) η' hs
          · cases i with
            | zero => trivial
            | succ i =>
              refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
              cases hstep
              exact hK.ret i (by omega) v (hs.agree (ha.mono hQ.2.2.2))
      | iterDone hge =>
        refine hK.norm j (by omega) η ((Goes.sound hexit ?_).agree (ha.mono hQ.1))
        refine ((hI.assume h0).assume ?_).assume ?_
        · simp only [Fact.holds, he, heb]; omega
        · show ρi.d S.n = 0 ∨ _ = _
          rw [he, heb, hi]; omega

/-! ## Unfolding -/

/-- Any list's first (or last) item and the rest are values for fresh variables. -/
theorem unfold_sat {S : State} {ρ η s d l t} (hw : S.wf) (hs : S.sat ρ η)
    (hsc : scopedS S.n s)
    (ht : evS (ρ.extend ⟨fun _ => d, fun _ => l⟩ 0 S.n) t = evS ρ s) :
    State.sat ⟨S.n + 1, .seq s t :: S.facts, S.env⟩
      (ρ.extend ⟨fun _ => d, fun _ => l⟩ 0 S.n) η := by
  have ha := extend_agree ρ ⟨fun _ => d, fun _ => l⟩ 0 S.n
  have hS := hs.agree hw ha
  refine ⟨fun φ hφ => ?_, hS.2⟩
  cases hφ with
  | head => simp only [Fact.holds, ht]; exact (evS_agree ha hsc).symm
  | tail _ hφ => exact hS.1 φ hφ

/-! ## The main lemma -/

/-- The same work left to do, where the first has b.andThen c and the second has
b, and then c. -/
inductive Later : Stack → Stack → Prop
  | here {b c K} : Later (.seq (b.andThen c) K) (.seq b (.seq c K))
  | seq {c K K'} : Later K K' → Later (.seq c K) (.seq c K')
  | loop {x c i hi K K'} : Later K K' → Later (.loop x c i hi K) (.loop x c i hi K')
  | call {x η K K'} : Later K K' → Later (.call x η K) (.call x η K')

inductive LaterC : Cfg → Cfg → Prop
  | cmd {b c η K} : LaterC (.run (b.andThen c) η K) (.run b η (.seq c K))
  | run {c η K K'} : Later K K' → LaterC (.run c η K) (.run c η K')
  | iter {x c i hi η K K'} : Later K K' → LaterC (.iter x c i hi η K) (.iter x c i hi η K')
  | retv {v K K'} : Later K K' → LaterC (.retv v K) (.retv v K')

/-- The first is at most one step behind the second. -/
theorem LaterC.safe {P R} : ∀ {j C C'}, LaterC C C' → Safe P R (j + 1) C → Safe P R j C'
  | 0, _, _, _, _ => trivial
  | j + 1, _, _, .cmd (b := b), h => by
    cases b
    case seq x y =>
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep
      exact LaterC.safe (.run .here) (h.2 _ .seq)
    all_goals exact h.2 _ .seq
  | j + 1, _, _, .iter hK, h => by
    refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
    cases hstep with
    | iterMore hi => exact LaterC.safe (.run (.loop hK)) (h.2 _ (.iterMore hi))
    | iterDone hi => exact LaterC.safe (.run hK) (h.2 _ (.iterDone hi))
  | j + 1, _, _, .retv hK, h => by
    refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
    cases hK with
    | here =>
      cases hstep
      cases j with
      | zero => trivial
      | succ j =>
        refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
        cases hstep
        exact (h.2 _ .retSeq |> Safe.pred |> Safe.pred)
    | seq hK => cases hstep; exact LaterC.safe (.retv hK) (h.2 _ .retSeq)
    | loop hK => cases hstep; exact LaterC.safe (.retv hK) (h.2 _ .retLoop)
    | call hK => cases hstep; exact LaterC.safe (.run hK) (h.2 _ .retCall)
  | j + 1, _, _, .run hK, h => by
    refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
    cases hstep with
    | seq => exact LaterC.safe (.run (.seq hK)) (h.2 _ .seq)
    | skipSeq =>
      cases hK with
      | here => exact LaterC.safe .cmd (h.2 _ .skipSeq)
      | seq hK => exact LaterC.safe (.run hK) (h.2 _ .skipSeq)
    | skipLoop => cases hK with | loop hK => exact LaterC.safe (.iter hK) (h.2 _ .skipLoop)
    | skipNil => cases hK
    | skipCall => cases hK with | call hK => exact (h.2 _ .skipCall).elim
    | set hv => exact LaterC.safe (.run hK) (h.2 _ (.set hv))
    | setErr hv => exact (h.2 _ (.setErr hv)).elim
    | callFn ha hf => exact LaterC.safe (.run (.call hK)) (h.2 _ (.callFn ha hf))
    | callPrim ha hf hd ho => exact LaterC.safe (.run hK) (h.2 _ (.callPrim ha hf hd ho))
    | callErr ha hf hd => exact (h.2 _ (.callErr ha hf hd)).elim
    | callArgs ha => exact (h.2 _ (.callArgs ha)).elim
    | ret hv => exact LaterC.safe (.retv hK) (h.2 _ (.ret hv))
    | retErr hv => exact (h.2 _ (.retErr hv)).elim
    | raise => cases j <;> trivial
    | assertT hb => exact LaterC.safe (.run hK) (h.2 _ (.assertT hb))
    | assertF hb => cases j <;> trivial
    | assertErr hb => exact (h.2 _ (.assertErr hb)).elim
    | iteT hb => exact LaterC.safe (.run hK) (h.2 _ (.iteT hb))
    | iteF hb => exact LaterC.safe (.run hK) (h.2 _ (.iteF hb))
    | iteErr hb => exact (h.2 _ (.iteErr hb)).elim
    | loop hy hz => exact LaterC.safe (.iter hK) (h.2 _ (.loop hy hz))
    | loopErr hn => exact (h.2 _ (.loopErr hn)).elim
    | brkSeq =>
      cases hK with
      | here =>
        cases j with
        | zero => trivial
        | succ j =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep
          exact (h.2 _ .brkSeq |> Safe.pred |> Safe.pred)
      | seq hK => exact LaterC.safe (.run hK) (h.2 _ .brkSeq)
    | brkLoop => cases hK with | loop hK => exact LaterC.safe (.run hK) (h.2 _ .brkLoop)
    | brkNil => cases hK
    | brkCall => cases hK with | call hK => exact (h.2 _ .brkCall).elim
    | contSeq =>
      cases hK with
      | here =>
        cases j with
        | zero => trivial
        | succ j =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep
          exact (h.2 _ .contSeq |> Safe.pred |> Safe.pred)
      | seq hK => exact LaterC.safe (.run hK) (h.2 _ .contSeq)
    | contLoop => cases hK with | loop hK => exact LaterC.safe (.iter hK) (h.2 _ .contLoop)
    | contNil => cases hK
    | contCall => cases hK with | call hK => exact (h.2 _ .contCall).elim

/-- Running c after either branch is running it in both. -/
theorem split_safe {P R b c₁ c₂ c η K} : ∀ {j},
    Safe P R j (.run (.ite b (c₁.andThen c) (c₂.andThen c)) η K) →
    Safe P R j (.run (.seq (.ite b c₁ c₂) c) η K)
  | 0, _ => trivial
  | 1, _ => Safe.of_step (by simp [Cfg.final]) fun _ _ => trivial
  | j + 2, h => by
    refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
    cases hstep
    refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
    cases hstep with
    | iteT hb => exact LaterC.safe .cmd (h.2 _ (.iteT hb))
    | iteF hb => exact LaterC.safe .cmd (h.2 _ (.iteF hb))
    | iteErr hb => exact (h.2 _ (.iteErr hb)).elim

theorem typed_safe {O G P R} {k : Nat} (hfun : ∀ j, j < k → FunsSafe P G R j)
    (hprim : ∀ f s, G f s → P.fn f = none → Conforms (P.prim f) s)
    {S c Q} (h : Typed O G S c Q) :
    ∀ j, j ≤ k → ∀ ρ η K, S.sat ρ η → Accepts P R j Q ρ K →
      Safe P R j (.run c η K) := by
  induction h with
  | skip h => intro j _ ρ η K hs hK; exact hK.norm j (Nat.le_refl _) η (h.sound hs)
  | brk h => intro j _ ρ η K hs hK; exact hK.brk j (Nat.le_refl _) η (h.sound hs)
  | cont h => intro j _ ρ η K hs hK; exact hK.cont j (Nat.le_refl _) η (h.sound hs)
  | raise =>
    intro j _ ρ η K _ _
    cases j with
    | zero => trivial
    | succ j =>
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep; cases j <;> trivial
  | ret hy h =>
    intro j _ ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨v, hv, hh⟩ := hs.2 _ _ hy
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | ret hv' =>
        obtain rfl := Option.some.inj (hv.symm.trans hv')
        refine hK.ret j (by omega) v (h.sound ⟨hs.1, fun x τ hx => ?_⟩)
        rcases upd_some (η := fun _ => none) (x := 0) hx with ⟨rfl, rfl⟩ | ⟨_, hx⟩
        · exact ⟨v, upd_same .., hh⟩
        · exact absurd hx (by simp)
      | retErr hv' => simp [hv] at hv'
  | set hr h =>
    intro j _ ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨v, hv, hh⟩ := Rhs.sound hs hr
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | set hv' =>
        obtain rfl := Option.some.inj (hv.symm.trans hv')
        exact hK.norm j (by omega) _ (h.sound (hs.set hh))
      | setErr hv' => simp [hv] at hv'
  | assert hb h =>
    intro j _ ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨t, ht, hh⟩ := Test.sound hs _ hb
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | assertT ht' =>
        rw [ht] at ht'
        exact hK.norm j (by omega) _
          (h.sound (hs.assume (hh.1 (Option.some.inj ht'))))
      | assertF _ => cases j <;> trivial
      | assertErr ht' => simp [ht] at ht'
  | @cases S c Q φ _ _ ih₁ ih₂ =>
    intro j hj ρ η K hs hK
    by_cases h : φ.holds ρ
    · exact ih₁ j hj ρ η K (hs.assume h) hK
    · exact ih₂ j hj ρ η K (hs.assume h) hK
  | split _ ih => exact fun j hj ρ η K hs hK => split_safe (ih j hj ρ η K hs hK)
  | seq hQ _ _ iha ihb =>
    intro j hj ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep
      refine iha j (by omega) ρ η _ hs ⟨fun i hi η' hs' => ?_, fun i hi η' hs' => ?_,
        fun i hi η' hs' => ?_, fun i hi v hs' => ?_⟩
      · cases i with
        | zero => trivial
        | succ i =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep
          obtain ⟨ρ', ha, hs'⟩ := hs'
          exact ihb i (by omega) ρ' η' K hs' ((hK.mono (by omega)).agree hQ ha)
      · cases i with
        | zero => trivial
        | succ i =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep; exact hK.brk i (by omega) η' hs'
      · cases i with
        | zero => trivial
        | succ i =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep; exact hK.cont i (by omega) η' hs'
      · cases i with
        | zero => trivial
        | succ i =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep; exact hK.ret i (by omega) v hs'
  | ite hb _ _ ih₁ ih₂ =>
    intro j hj ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨t, ht, hh⟩ := Test.sound hs _ hb
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | iteT ht' =>
        rw [ht] at ht'
        exact ih₁ j (by omega) ρ η K (hs.assume (hh.1 (Option.some.inj ht')))
          (hK.mono (by omega))
      | iteF ht' =>
        rw [ht] at ht'
        have : ¬ t = true := by simp [Option.some.inj ht']
        exact ih₂ j (by omega) ρ η K (hs.assume fun h => this (hh.2 h))
          (hK.mono (by omega))
      | iteErr ht' => simp [ht] at ht'
  | @call S Q x f ys s σ hG hw hσ hb hargs hreq h =>
    intro j hj ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨vs, hvs, hall⟩ := args_sound hs hargs
      have hreq' : ∀ φ ∈ s.requires, φ.holds (ρ.comp σ) := fun φ hφ =>
        (Fact.sub_holds ..).1 (O.sound (hreq φ hφ) ρ hs.1)
      -- what the caller does with any result that the signature allows
      have hback : ∀ i, i ≤ j → ∀ v ρ', Agree s.n (ρ.comp σ) ρ' →
          (∀ φ ∈ s.ensures, φ.holds ρ') → s.ret.has ρ' v →
          Safe P R i (.run .skip (upd η x v) K) := by
        intro i hi v ρ' ha he hv
        exact hK.norm i (by omega) _ ((h.sound (after_sat hw hs hσ ha he hv)).agree
          ((extend_agree ρ ρ' s.n S.n).mono hb))
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | callFn hvs' hf =>
        obtain rfl := Option.some.inj (hvs.symm.trans hvs')
        refine hfun j (by omega) f s _ hG hf (ρ.comp σ) vs _ hall hreq' ?_
        intro i hi v ρ' ha he hv
        cases i with
        | zero => trivial
        | succ i =>
          refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
          cases hstep; exact hback i (by omega) v ρ' ha he hv
      | callPrim hvs' hf hd hout =>
        obtain rfl := Option.some.inj (hvs.symm.trans hvs')
        obtain ⟨ρ', ha, he, hv⟩ := (hprim f s hG hf (ρ.comp σ) vs hall hreq').2 _ hout
        exact hback j (Nat.le_refl _) _ ρ' ha he hv
      | callErr hvs' hf hd =>
        obtain rfl := Option.some.inj (hvs.symm.trans hvs')
        exact absurd (hprim f s hG hf (ρ.comp σ) vs hall hreq').1 hd
      | callArgs hvs' => simp [hvs] at hvs'
  | @loop S Q x y z c a b I hw hQ hy hz hentry _ hexit ih =>
    intro j hj ρ η K hs hK
    cases j with
    | zero => trivial
    | succ j =>
      obtain ⟨v, hv, hv'⟩ := hs.2 _ _ hy
      obtain ⟨w, hw', hw''⟩ := hs.2 _ _ hz
      cases v <;> simp only [Ty.has] at hv'
      cases w <;> simp only [Ty.has] at hw''
      rename_i lo hi
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep with
      | loop hy' hz' =>
        rw [hv] at hy'; rw [hw'] at hz'
        simp only [Option.some.injEq, Value.int.injEq] at hy' hz'
        subst hy'; subst hz'
        obtain ⟨ρ', ha, hI⟩ := hentry.sound hs
        have hi0 := hI.1 _ (List.mem_cons_self ..)
        have hI' : I.sat ρ' η := ⟨fun φ hφ => hI.1 φ (List.mem_cons_of_mem _ hφ), hI.2⟩
        have := iter_safe (O := O) (I := I) (x := x) (c := c) (a := a) (b := b)
          (fun ρ' ha => ⟨(Dim.agree ha (hw.2 _ _ hy)).symm, (Dim.agree ha (hw.2 _ _ hz)).symm⟩)
          hQ (hK.mono (Nat.le_succ j)) (fun i hi => ih i (by omega)) hexit
          j (Nat.le_refl _) 0 ρ' η (Int.le_refl _) (.inl rfl) ha hi0 hI'
        rw [Int.add_zero, hv', hw''] at this
        exact this
      | loopErr h => exact absurd ⟨_, _, hv, hw'⟩ h
  | absurd h =>
    intro j _ ρ η K hs _
    exact (O.sound h ρ hs.1).elim
  | weaken hQ h _ ih =>
    intro j hj ρ η K hs hK
    obtain ⟨ρ', ha, hs'⟩ := h.sound hs
    exact ih j hj ρ' η K hs' (hK.agree hQ ha)
  | known hx hφ _ ih =>
    intro j hj ρ η K hs hK
    obtain ⟨v, _, hh⟩ := hs.2 _ _ hx
    exact ih j hj ρ η K (hs.assume (hφ.sound hh)) hK
  | @unfoldL S c Q s hw hsc hQ hr _ ih =>
    intro j hj ρ η K hs hK
    have hlen := O.sound hr ρ hs.1
    simp only [Fact.holds, Dim.ev, rankE_ev] at hlen
    cases hl : evS ρ s with
    | nil => simp [hl] at hlen
    | cons d l =>
      refine ih j hj (ρ.extend ⟨fun _ => d, fun _ => l⟩ 0 S.n) η K
        (unfold_sat hw hs hsc ?_) (hK.agree hQ (extend_agree _ _ _ _))
      simp [evS, Item.ev, Dim.ev, Valn.extend, hl]
  | @unfoldR S c Q s hw hsc hQ hr _ ih =>
    intro j hj ρ η K hs hK
    have hlen := O.sound hr ρ hs.1
    simp only [Fact.holds, Dim.ev, rankE_ev] at hlen
    have hne : evS ρ s ≠ [] := by intro h; simp [h] at hlen
    refine ih j hj (ρ.extend ⟨fun _ => (evS ρ s).getLast hne, fun _ => (evS ρ s).dropLast⟩ 0 S.n)
      η K (unfold_sat hw hs hsc ?_) (hK.agree hQ (extend_agree _ _ _ _))
    simp [evS, Item.ev, Dim.ev, Valn.extend, List.dropLast_concat_getLast hne]

/-! ## Programs -/

theorem nowhere_empty {ρ η} : ¬ nowhere.sat ρ η := by
  rintro ⟨ρ', _, h, _⟩
  exact h .ff (List.mem_cons_self ..)

theorem entry_sat {s : Sig} {ρ vs} (h : All2 (fun v τ => Ty.has ρ τ v) vs s.params)
    (hr : ∀ φ ∈ s.requires, φ.holds ρ) : s.entry.sat ρ (bind vs) := by
  refine ⟨hr, ?_⟩
  show ∀ x τ, s.params[x]? = some τ → ∃ v, vs[x]? = some v ∧ Ty.has ρ τ v
  clear hr
  generalize s.params = ps at h
  induction h with
  | nil => intro x τ hx; simp at hx
  | cons hv _ ih =>
    intro x τ hx
    cases x with
    | zero => simp at hx; subst hx; exact ⟨_, by simp, hv⟩
    | succ x => simpa using ih x τ (by simpa using hx)

/-- Every function is safe wherever its signatures let it be called, for any
number of steps: recursion is by induction on them. -/
theorem funs_safe {O G P R} (hP : ProgramOk O G P) : ∀ k, FunsSafe P G R k := by
  intro k
  induction k using Nat.strongRecOn with
  | ind k ih =>
    intro f s c hG hf ρ vs K hall hreq hK
    have hbody := hP f s hG
    simp only [hf] at hbody
    refine typed_safe ih (fun f s hG hf => ?_) hbody k (Nat.le_refl _) ρ _ K
      (entry_sat hall hreq) ⟨fun j _ η h => (nowhere_empty h).elim,
        fun j _ η h => (nowhere_empty h).elim, fun j _ η h => (nowhere_empty h).elim,
        fun j hj v h => ?_⟩
    · have := hP f s hG
      simpa only [hf] using this
    · obtain ⟨ρ', ha, hs⟩ := h
      obtain ⟨w, hw, hh⟩ := hs.2 0 s.ret (by simp [Sig.exit, upd])
      rw [upd_same] at hw
      obtain rfl := Option.some.inj hw
      exact hK j hj v ρ' ha hs.1 hh

theorem Safe.steps {P R c c'} (h : Steps P c c') : (∀ k, Safe P R k c) → ∀ k, Safe P R k c' := by
  induction h with
  | refl => exact id
  | @step a b _ hs _ ih =>
    intro hc
    refine ih fun k => ?_
    have := hc (k + 1)
    cases a <;> first | exact this.2 _ hs | cases hs

/-- **Soundness.** In a well-typed program, call a function f on arguments vs
that one of its signatures s accepts: for some values ρ of s's variables, vs are
in its parameter types and its requires hold. Then no configuration that's reached
is the shape error, every one that isn't final has a step, and if it returns, the
value is in s's return type, for some values of its existentials that satisfy its
ensures. -/
theorem soundness {O : Oracle} {G : Sigs} {P : Program} (hP : ProgramOk O G P)
    {f : Nat} {s : Sig} {c : Cmd} (hG : G f s) (hf : P.fn f = some c)
    {ρ : Valn} {vs : List Value} (hvs : All2 (fun v τ => Ty.has ρ τ v) vs s.params)
    (hreq : ∀ φ ∈ s.requires, φ.holds ρ)
    {r : Cfg} (hr : Steps P (.run c (bind vs) .nil) r) :
    r ≠ .err ∧ (r.final ∨ ∃ r', Step P r r') ∧
    ∀ v, r = .fin v → ∃ ρ', Agree s.n ρ ρ' ∧ (∀ φ ∈ s.ensures, φ.holds ρ') ∧
      s.ret.has ρ' v := by
  have hsafe : ∀ k, Safe P (fun v => ∃ ρ', Agree s.n ρ ρ' ∧
      (∀ φ ∈ s.ensures, φ.holds ρ') ∧ s.ret.has ρ' v) k (.run c (bind vs) .nil) := by
    intro k
    refine funs_safe hP k f s c hG hf ρ vs .nil hvs hreq fun j _ v ρ' ha he hv => ?_
    cases j with
    | zero => trivial
    | succ j =>
      refine Safe.of_step (by simp [Cfg.final]) fun c' hstep => ?_
      cases hstep
      cases j with
      | zero => trivial
      | succ j => exact ⟨ρ', ha, he, hv⟩
  have h := Safe.steps hr hsafe 1
  refine ⟨fun he => ?_, progress P r, fun v hv => ?_⟩
  · subst he; exact h
  · subst hv; exact h

end ShapeCalculus
