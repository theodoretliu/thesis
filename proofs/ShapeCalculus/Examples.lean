import ShapeCalculus.Soundness

/-!
# The theorem isn't about nothing

A solver that meets the oracle's assumption, primitives that conform to their
stubs, and programs that are typed: a stack of layers over any batch shape, and
a loop that grows an array. Then the loop that the checker accepted before its
base case was checked, with the run that shows why it must be.
-/

namespace ShapeCalculus.Examples

/-! ## Primitives -/

/-- A primitive that returns f of its arguments, where it's defined. -/
def _root_.ShapeCalculus.Prim.ofFun (f : List Value → Option Value) : Prim where
  dom vs := (f vs).isSome
  out vs v := f vs = some v
  total _ h := Option.isSome_iff_exists.1 h

/-- zeros(n), an error for n < 0. -/
def zeros : Prim := .ofFun fun
  | [.int k] => if 0 ≤ k then some (.arr [k.toNat]) else none
  | _ => none

/-- cat((x, y), dim=0): the dims after the first must agree. -/
def cat : Prim := .ofFun fun
  | [.arr (a :: s), .arr (b :: t)] => if s = t then some (.arr ((a + b) :: s)) else none
  | _ => none

/-- x @ w for a matrix w: x's last dim must be w's first. -/
def matmul : Prim := .ofFun fun
  | [.arr s, .arr [k, p]] =>
    if s.length ≥ 2 ∧ s.getLast? = some k then some (.arr (s.dropLast ++ [p])) else none
  | _ => none

/-- nonzero(x): how many there are depends on x's entries. -/
def nonzero : Prim where
  dom vs := ∃ s, vs = [.arr s]
  out vs v := ∃ s k, vs = [.arr s] ∧ v = .arr [k, s.length] ∧ (k : Int) ≤ iprod (nats s)
  total := by
    rintro _ ⟨s, rfl⟩
    refine ⟨_, s, 0, rfl, rfl, ?_⟩
    induction s with
    | nil => simp [nats, iprod]
    | cons a s ih =>
      have : iprod (nats (a :: s)) = (a : Int) * iprod (nats s) := rfl
      rw [this]; exact Int.mul_nonneg (Int.natCast_nonneg a) (by simpa using ih)

abbrev v (x : Nat) : Dim := .var x
abbrev d (e : Dim) : Item := .dim e
abbrev B : Item := .lst 0

/-- def zeros(n: int) -> [n], which requires n >= 0 -/
def zerosSig : Sig := ⟨1, [.int (v 0)], [.le (.lit 0) (v 0)], 0, [], .arr [d (v 0)]⟩
/-- def cat(x: [a, *B], y: [b, *B]) -> [a+b, *B] -/
def catSig : Sig := ⟨2, [.arr [d (v 0), B], .arr [d (v 1), B]], [], 0, [],
  .arr [d (.bin .add (v 0) (v 1)), B]⟩
/-- def matmul(x: [*B, m, k], w: [k, p]) -> [*B, m, p] -/
def matmulSig : Sig := ⟨3, [.arr [B, d (v 0), d (v 1)], .arr [d (v 1), d (v 2)]], [], 0, [],
  .arr [B, d (v 0), d (v 2)]⟩
/-- def nonzero(x: [*B]) -> [k, rank(B)], for some k <= prod(B) -/
def nonzeroSig : Sig := ⟨1, [.arr [B]], [], 1, [.le (v 1) (.prod 0)],
  .arr [d (v 1), d (.rank 0)]⟩

theorem nats_cons {x : Int} {s : List Int} {l : List Nat} (h : x :: s = nats l) :
    ∃ a t, l = a :: t ∧ x = a ∧ s = nats t := by
  cases l with
  | nil => simp [nats] at h
  | cons a t => simp only [nats, List.map_cons, List.cons.injEq] at h; exact ⟨a, t, rfl, h.1, h.2⟩

theorem nats_nil {l : List Nat} (h : [] = nats l) : l = [] := by
  cases l <;> simp_all [nats]

theorem nats_inj {s t : List Nat} (h : nats s = nats t) : s = t := by
  induction s generalizing t with
  | nil => exact (nats_nil h).symm
  | cons a s ih =>
    obtain ⟨b, u, rfl, hb, hs⟩ := nats_cons h
    rw [ih hs]; congr; exact Int.ofNat.inj hb

theorem nats_append {s : List Int} {a b} {l : List Nat} (h : s ++ [a, b] = nats l) :
    ∃ t m k, l = t ++ [m, k] ∧ s = nats t ∧ a = Int.ofNat m ∧ b = Int.ofNat k := by
  induction s generalizing l with
  | nil =>
    obtain ⟨m, t, rfl, hm, h⟩ := nats_cons h
    obtain ⟨k, t, rfl, hk, h⟩ := nats_cons h
    obtain rfl := nats_nil h
    exact ⟨[], m, k, rfl, rfl, hm, hk⟩
  | cons x s ih =>
    obtain ⟨y, t, rfl, hy, h⟩ := nats_cons h
    obtain ⟨t, m, k, rfl, rfl, hm, hk⟩ := ih h
    exact ⟨y :: t, m, k, rfl, by simp [nats, hy], hm, hk⟩

theorem zeros_ok : Conforms zeros zerosSig := by
  rintro ρ vs hvs hreq
  have hn : (0 : Int) ≤ ρ.d 0 := hreq _ (List.mem_singleton.2 rfl)
  cases hvs with | cons h hvs => cases hvs with | nil =>
  rename_i a
  cases a <;> simp only [Ty.has, Dim.ev] at h
  subst h
  refine ⟨by simp [zeros, Prim.ofFun, hn], fun v hv => ⟨ρ, Agree.refl _ _, by simp [zerosSig], ?_⟩⟩
  simp only [zeros, Prim.ofFun, hn, ite_true, Option.some.injEq] at hv
  subst hv
  simp [zerosSig, Ty.has, evS, Item.ev, Dim.ev, nats, Int.toNat_of_nonneg hn]

theorem cat_ok : Conforms cat catSig := by
  rintro ρ vs hvs -
  cases hvs with | cons h hvs => cases hvs with | cons h' hvs => cases hvs with | nil =>
  rename_i x y
  cases x <;> simp only [Ty.has] at h
  cases y <;> simp only [Ty.has] at h'
  obtain ⟨a, s, rfl, ha, hs⟩ := nats_cons h
  obtain ⟨b, t, rfl, hb, ht⟩ := nats_cons h'
  obtain rfl := nats_inj (hs.symm.trans ht)
  refine ⟨by simp [cat, Prim.ofFun], fun v hv => ⟨ρ, Agree.refl _ _, by simp [catSig], ?_⟩⟩
  simp only [cat, Prim.ofFun, ite_true, Option.some.injEq] at hv
  subst hv
  simp only [Dim.ev] at ha hb
  replace hs : ρ.l 0 = nats s := by simpa [evS, Item.ev] using hs
  simp [catSig, Ty.has, evS, Item.ev, Dim.ev, Op.ap, nats, ha, hb, hs]

theorem matmul_ok : Conforms matmul matmulSig := by
  rintro ρ vs hvs -
  cases hvs with | cons h hvs => cases hvs with | cons h' hvs => cases hvs with | nil =>
  rename_i x y
  cases x <;> simp only [Ty.has] at h
  cases y <;> simp only [Ty.has] at h'
  obtain ⟨t, m, k, rfl, hB, hm, hk⟩ := nats_append h
  obtain ⟨k', w, rfl, hk', hw⟩ := nats_cons h'
  obtain ⟨p, w, rfl, hp, hw⟩ := nats_cons hw
  obtain rfl := nats_nil hw
  obtain rfl : k = k' := Int.ofNat.inj (hk.symm.trans hk')
  refine ⟨by simp [matmul, Prim.ofFun], fun v hv => ⟨ρ, Agree.refl _ _, by simp [matmulSig], ?_⟩⟩
  have hdl : (t ++ [m, k]).dropLast = t ++ [m] := by
    rw [show t ++ [m, k] = (t ++ [m]) ++ [k] by simp, List.dropLast_concat]
  simp [matmul, Prim.ofFun, hdl] at hv
  subst hv
  simp only [Item.ev] at hB
  simp only [Dim.ev] at hm hp
  simp [matmulSig, Ty.has, evS, Item.ev, Dim.ev, nats, hB, hm, hp]

theorem nonzero_ok : Conforms nonzero nonzeroSig := by
  rintro ρ vs hvs -
  cases hvs with | cons h hvs => cases hvs with | nil =>
  rename_i x
  cases x <;> simp only [Ty.has] at h
  rename_i s
  simp only [evS, Item.ev, List.append_nil] at h
  refine ⟨⟨s, rfl⟩, ?_⟩
  rintro _ ⟨s', k, hs, rfl, hk⟩
  simp only [List.cons.injEq, Value.arr.injEq, and_true] at hs
  subst hs
  refine ⟨⟨fun x => if x = 1 then k else ρ.d x, ρ.l⟩, ?_, ?_, ?_⟩
  · intro x hx
    have : x ≠ 1 := by simp only [nonzeroSig] at hx; omega
    simp [this]
  · simp [nonzeroSig, Fact.holds, Dim.ev, h, hk]
  · simp [nonzeroSig, Ty.has, evS, Item.ev, Dim.ev, h, nats]

/-! ## Programs -/

/-- `def stack(x: [*B, m, k], w: [k, k], n: int) -> [*B, m, k]:`
    `for i in range(0, n): x = x @ w`
    `return x` -/
def stackBody : Cmd :=
  .seq (.set 3 (.lit 0)) (.seq (.loop 4 3 2 (.call 0 2 [0, 1])) (.ret 0))

def stackSig : Sig := ⟨3, [.arr [B, d (v 0), d (v 1)], .arr [d (v 1), d (v 1)], .int (v 2)],
  [], 0, [], .arr [B, d (v 0), d (v 1)]⟩

/-- `def pad(x: [m], n: int) -> [m + max(0, n)]:`
    `for i in range(0, n): x = cat((x, zeros(1)))`
    `return x` -/
def padBody : Cmd :=
  .seq (.set 2 (.lit 0)) (.seq (.set 3 (.lit 1)) (.seq
    (.loop 4 2 1 (.seq (.call 5 0 [3]) (.call 0 1 [0, 5]))) (.ret 0)))

def padSig : Sig := ⟨2, [.arr [d (v 0)], .int (v 1)], [], 0, [],
  .arr [d (.bin .add (v 0) (.bin .max (.lit 0) (v 1)))]⟩

/-- `x = zeros(1)`; `for i in range(0, 2): x = zeros(0)`; `return x` -/
def onceBody : Cmd :=
  .seq (.set 1 (.lit 0)) (.seq (.set 2 (.lit 1)) (.seq (.set 3 (.lit 2)) (.seq
    (.call 0 0 [2]) (.seq (.loop 4 1 3 (.call 0 0 [1])) (.ret 0)))))

def P : Program where
  fn := fun | 10 => some stackBody | 11 => some padBody | 12 => some onceBody | _ => none
  prim := fun | 0 => zeros | 1 => cat | 2 => matmul | _ => nonzero

/-- The primitives' signatures and the two functions'. -/
inductive G : Nat → Sig → Prop
  | zeros : G 0 zerosSig
  | cat : G 1 catSig
  | matmul : G 2 matmulSig
  | nonzero : G 3 nonzeroSig
  | stack : G 10 stackSig
  | pad : G 11 padSig

/-- A state is one of its own. -/
theorem goes_id {S : State} {b : Nat} : Goes semantic S ⟨b, S⟩ := by
  have hd : ∀ e : Dim, ∀ ρ, (e.sub Subst.id).ev ρ = e.ev ρ := fun e ρ => by
    rw [Dim.sub_ev]; congr 1; simp [Valn.comp, Subst.id, Dim.ev, evS, Item.ev]
  have hρ : ∀ ρ : Valn, ρ.comp Subst.id = ρ := fun ρ => by
    simp [Valn.comp, Subst.id, Dim.ev, evS, Item.ev]
  have hs : ∀ s : Shape, ∀ ρ, evS ρ (subS Subst.id s) = evS ρ s := fun s ρ => by
    rw [subS_ev, hρ]
  have hle : ∀ Φ τ, Le semantic Φ τ (τ.sub Subst.id) := by
    intro Φ τ
    induction τ with
    | arr s => exact .arr fun ρ _ => (hs s ρ).symm
    | shp s => exact .shp fun ρ _ => (hs s ρ).symm
    | int e => exact .int fun ρ _ => (hd e ρ).symm
    | intU => exact .intUU
    | unit => exact .unit
    | pair _ _ iha ihb => exact .pair iha ihb
    | opt _ ih => exact .opt ih
    | list e s => exact .list (fun ρ _ => (hd e ρ).symm) fun ρ _ => (hs s ρ).symm
  refine ⟨Subst.id, fun _ _ => ⟨rfl, rfl⟩, fun φ hφ ρ h => ?_, fun x τ hx => ⟨τ, hx, hle _ τ⟩⟩
  rw [Fact.sub_holds, hρ]; exact h φ hφ

/-- Locals, given as a list. -/
def Γ (l : List (Nat × Ty)) : Nat → Option Ty := fun x => l.lookup x

theorem Γ_mem {l : List (Nat × Ty)} {x τ} (h : Γ l x = some τ) : (x, τ) ∈ l := by
  induction l with
  | nil => simp [Γ] at h
  | cons p l ih =>
    obtain ⟨y, τ'⟩ := p
    simp only [Γ, List.lookup_cons] at h
    split at h
    · rename_i hxy; simp at hxy h; subst hxy; subst h; exact .head _
    · exact .tail _ (ih h)

theorem goes {S : State} {b n fs l} (θ : Subst)
    (hb : ∀ x, x < b → θ.d x = .var x ∧ θ.l x = [.lst x])
    (hf : ∀ φ ∈ fs, semantic.proves S.facts (Fact.sub θ φ))
    (he : ∀ p ∈ l, ∃ τ', S.env p.1 = some τ' ∧ Le semantic S.facts τ' (p.2.sub θ)) :
    Goes semantic S ⟨b, ⟨n, fs, Γ l⟩⟩ :=
  ⟨θ, hb, hf, fun x τ h => he (x, τ) (Γ_mem h)⟩

theorem goes_ret {S : State} {n m fs τ τ'} (θ : Subst)
    (hb : ∀ x, x < n → θ.d x = .var x ∧ θ.l x = [.lst x])
    (hf : ∀ φ ∈ fs, semantic.proves S.facts (Fact.sub θ φ))
    (he : Le semantic S.facts τ' (τ.sub θ)) :
    Goes semantic { S with env := upd (fun _ => none) 0 τ' }
      ⟨n, ⟨m, fs, upd (fun _ => none) 0 τ⟩⟩ := by
  refine ⟨θ, hb, hf, fun x τ₁ h => ?_⟩
  rcases upd_some (η := fun _ => none) (x := 0) h with ⟨rfl, rfl⟩ | ⟨_, h⟩
  · exact ⟨τ', rfl, he⟩
  · exact absurd h (by simp)

theorem wf {n fs l} (hf : ∀ φ ∈ fs, Fact.scoped n φ) (he : ∀ p ∈ l, Ty.scoped n p.2) :
    State.wf ⟨n, fs, Γ l⟩ := ⟨hf, fun x τ h => he (x, τ) (Γ_mem h)⟩

/-- Substitutions given by lists, for the variables that matter. -/
def sb (ds : List Dim) (ls : List Shape) : Subst :=
  ⟨fun x => ds.getD x (.var x), fun A => ls.getD A [.lst A]⟩

/-- For a stack's layers, the invariant is the shape before the loop. -/
theorem stack_ok : Typed semantic G stackSig.entry stackBody stackSig.exit := by
  let X : Ty := .arr [B, d (v 0), d (v 1)]
  let W : Ty := .arr [d (v 1), d (v 1)]
  let M : State := ⟨3, [], Γ [(0, X), (1, W), (2, .int (v 2)), (3, .int (.lit 0))]⟩
  let I : State := ⟨4, [], Γ [(0, X), (1, W)]⟩
  have hw : ∀ n, 3 ≤ n → X.scoped n ∧ W.scoped n := by
    intro n hn; simp [X, W, Ty.scoped, scopedS, Dim.scoped]; omega
  refine .seq (M := M) (by simp [Post.within, stackSig, Sig.exit, Sig.entry, nowhere]) ?_ ?_
  · refine .set rfl (goes Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp) ?_)
    simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
    exact ⟨⟨_, rfl, .arr (fun ρ _ => rfl)⟩, ⟨_, rfl, .arr (fun ρ _ => rfl)⟩, ⟨_, rfl, .int (fun ρ _ => rfl)⟩,
      ⟨_, rfl, .int (fun ρ _ => rfl)⟩⟩
  refine .seq (M := ⟨3, [], Γ [(0, X)]⟩)
    (by simp [Post.within, stackSig, Sig.exit, M, nowhere]) ?_ ?_
  · refine .loop (I := I) (a := .lit 0) (b := v 2) (wf (by simp) ?_)
      (by simp [Post.within, stackSig, Sig.exit, M, nowhere]) rfl rfl ?_ ?_ ?_
    · simp [hw 3 (Nat.le_refl _), Ty.scoped, Dim.scoped]
    · -- before the loop
      refine goes (sb [v 0, v 1, v 2, .lit 0] []) ?_ ?_ ?_
      · intro x hx
        match x, hx with
        | 0, _ => exact ⟨rfl, rfl⟩
        | 1, _ => exact ⟨rfl, rfl⟩
        | 2, _ => exact ⟨rfl, rfl⟩
      · intro φ hφ; simp [I] at hφ; subst hφ; intro ρ _; rfl
      · simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
        exact ⟨⟨_, rfl, .arr fun ρ _ => rfl⟩, ⟨_, rfl, .arr fun ρ _ => rfl⟩⟩
    · -- an iteration
      refine .call (s := matmulSig) (σ := sb [v 0, v 1, v 1] []) .matmul ?_ ?_ ?_ ?_ ?_ ?_
      · refine ⟨?_, fun x τ hx => ?_⟩
        · intro φ hφ
          simp [State.set, State.assume, I] at hφ
          rcases hφ with rfl | rfl <;> simp [Fact.scoped, Dim.scoped, State.set, State.assume, I, M]
        · rcases upd_some hx with ⟨rfl, rfl⟩ | ⟨_, hx⟩
          · simp [Ty.scoped, Dim.scoped, State.set, State.assume, I, M]
          · have := Γ_mem hx
            simp at this
            rcases this with ⟨_, rfl⟩ | ⟨_, rfl⟩
            · exact (hw 4 (by omega)).1
            · exact (hw 4 (by omega)).2
      · intro x hx
        match x, hx with
        | 0, _ => simp [sb, Dim.scoped, scopedS, State.set, State.assume, I]
        | 1, _ => simp [sb, Dim.scoped, scopedS, State.set, State.assume, I]
        | 2, _ => simp [sb, Dim.scoped, scopedS, State.set, State.assume, I]
      · simp [State.set, State.assume, I, M]
      · exact .cons ⟨_, rfl, .arr fun ρ _ => rfl⟩ (.cons ⟨_, rfl, .arr fun ρ _ => rfl⟩ .nil)
      · simp [matmulSig]
      · refine ⟨Subst.id, fun _ _ => ⟨rfl, rfl⟩, by simp [State.sub, I], fun x τ hx => ?_⟩
        simp only [State.sub, Option.map_eq_some_iff] at hx
        obtain ⟨τ, hx, rfl⟩ := hx
        have := Γ_mem hx
        simp at this
        rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
        · exact ⟨_, rfl, .arr fun ρ _ => rfl⟩
        · exact ⟨_, rfl, .arr fun ρ _ => rfl⟩
    · -- after it
      refine goes Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp) ?_
      simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
      exact ⟨_, rfl, .arr fun ρ _ => rfl⟩
  · exact .ret rfl (goes_ret Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp [stackSig])
      (.arr fun ρ _ => rfl))

theorem wf_assume {S : State} {φ} (h : S.wf) (hφ : φ.scoped S.n) : (S.assume φ).wf := by
  refine ⟨fun ψ hψ => ?_, h.2⟩
  cases hψ with
  | head => exact hφ
  | tail _ hψ => exact h.1 ψ hψ

theorem wf_set {S : State} {x τ} (h : S.wf) (hτ : τ.scoped S.n) : (S.set x τ).wf := by
  refine ⟨h.1, fun y τ' hy => ?_⟩
  rcases upd_some hy with ⟨rfl, rfl⟩ | ⟨_, hy⟩
  · exact hτ
  · exact h.2 y τ' hy

/-- For pad, the invariant names the iteration: after i of them, x is `[m + i]`. -/
theorem pad_ok : Typed semantic G padSig.entry padBody padSig.exit := by
  let N : Ty := .int (v 1)
  let one : Ty := .int (.lit 1)
  let X (e : Dim) : Ty := .arr [d e]
  let M₁ : State := ⟨2, [], Γ [(0, X (v 0)), (1, N), (2, .int (.lit 0))]⟩
  let M : State := ⟨2, [], Γ [(0, X (v 0)), (1, N), (2, .int (.lit 0)), (3, one)]⟩
  let r : Dim := .bin .add (v 0) (.bin .max (.lit 0) (v 1))
  let I : State := ⟨3, [], Γ [(0, X (.bin .add (v 0) (v 2))), (3, one)]⟩
  refine .seq (M := M₁) (by simp [Post.within, padSig, Sig.exit, Sig.entry, nowhere]) ?_ ?_
  · refine .set rfl (goes Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp) ?_)
    simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
    exact ⟨⟨_, rfl, .arr fun ρ _ => rfl⟩, ⟨_, rfl, .int fun ρ _ => rfl⟩,
      ⟨_, rfl, .int fun ρ _ => rfl⟩⟩
  refine .seq (M := M) (by simp [Post.within, padSig, Sig.exit, M₁, nowhere]) ?_ ?_
  · refine .set rfl (goes Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp) ?_)
    simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
    exact ⟨⟨_, rfl, .arr fun ρ _ => rfl⟩, ⟨_, rfl, .int fun ρ _ => rfl⟩,
      ⟨_, rfl, .int fun ρ _ => rfl⟩, ⟨_, rfl, .int fun ρ _ => rfl⟩⟩
  refine .seq (M := ⟨2, [], Γ [(0, X r)]⟩)
    (by simp [Post.within, padSig, Sig.exit, M, nowhere]) ?_ ?_
  · have hI : I.wf := by
      refine wf (by simp) ?_
      simp [X, one, Ty.scoped, scopedS, Dim.scoped]
    refine .loop (I := I) (a := .lit 0) (b := v 1) (wf (by simp) ?_)
      (by simp [Post.within, padSig, Sig.exit, M, nowhere]) rfl rfl ?_ ?_ ?_
    · simp [X, N, one, Ty.scoped, scopedS, Dim.scoped]
    · -- before the loop, i is 0
      refine goes (sb [v 0, v 1, .lit 0] []) ?_ ?_ ?_
      · intro x hx
        match x, hx with
        | 0, _ => exact ⟨rfl, rfl⟩
        | 1, _ => exact ⟨rfl, rfl⟩
      · intro φ hφ; simp [I] at hφ; subst hφ; intro ρ _; rfl
      · simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
        refine ⟨⟨_, rfl, .arr fun ρ _ => ?_⟩, ⟨_, rfl, .int fun ρ _ => rfl⟩⟩
        simp [Fact.holds, sb, subS, Item.sub, Dim.sub, evS, Item.ev, Dim.ev, Op.ap]
    · -- an iteration
      let S := ((I.assume (.le (.lit 0) (.var M.n))).assume
        (.lt (.bin .add (.lit 0) (.var M.n)) (v 1))).set 4 (.int (.bin .add (.lit 0) (.var M.n)))
      have hS : S.wf := wf_set (wf_assume (wf_assume hI
        (by simp [Fact.scoped, Dim.scoped, I, M])) (by simp [Fact.scoped, Dim.scoped, I, M, State.assume]))
        (by simp [Ty.scoped, Dim.scoped, I, M, State.assume])
      let S' : State := S.after 5 zerosSig (sb [.lit 1] [])
      refine .seq (M := S') ?_ ?_ ?_
      · simp [Post.within, padSig, Sig.exit, M, I, State.set, State.assume, nowhere]
      · refine .call (s := zerosSig) (σ := sb [.lit 1] []) .zeros hS ?_ ?_ ?_ ?_ goes_id
        · intro x hx
          match x, hx with
          | 0, _ => simp [sb, Dim.scoped, scopedS, State.set, State.assume, I]
        · exact Nat.le_refl _
        · exact .cons ⟨_, rfl, .int fun ρ _ => rfl⟩ .nil
        · intro φ hφ; simp [zerosSig] at hφ; subst hφ
          intro ρ _; simp [Fact.sub, Fact.holds, Dim.sub, sb, Dim.ev]
      · have hS' : S'.wf := by
          refine ⟨hS.1, fun x τ hx => ?_⟩
          rcases upd_some hx with ⟨rfl, rfl⟩ | ⟨_, hx⟩
          · simp [zerosSig, Ty.sub, subS, Item.sub, Dim.sub, Subst.fresh, sb, Ty.scoped,
              scopedS, Dim.scoped]
          · exact hS.2 x τ hx
        refine .call (s := catSig) (σ := sb [.bin .add (v 0) (v 2), .lit 1] [[]]) .cat hS'
          ?_ ?_ ?_ ?_ ?_
        · intro x hx
          match x, hx with
          | 0, _ => simp [sb, Dim.scoped, scopedS, S', S, State.after, State.set, State.assume, I, zerosSig]
          | 1, _ => simp [sb, Dim.scoped, scopedS, S', S, State.after, State.set, State.assume, I, zerosSig]
        · simp [S', S, State.after, State.set, State.assume, I, M]
        · exact .cons ⟨_, rfl, .arr fun ρ _ => rfl⟩ (.cons ⟨_, rfl, .arr fun ρ _ => rfl⟩ .nil)
        · simp [catSig]
        · refine ⟨Subst.id, fun _ _ => ⟨rfl, rfl⟩, by simp [State.sub, I], fun x τ hx => ?_⟩
          simp only [State.sub, Option.map_eq_some_iff] at hx
          obtain ⟨τ, hx, rfl⟩ := hx
          have := Γ_mem hx
          simp at this
          rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
          · refine ⟨_, rfl, .arr fun ρ _ => ?_⟩
            simp [Fact.holds, catSig, sb, Subst.fresh, Subst.one, Subst.id, M, subS, Item.sub, Dim.sub, evS,
              Item.ev, Dim.ev, Op.ap, Int.add_assoc]
          · exact ⟨_, rfl, .int fun ρ _ => rfl⟩
    · -- after it, i is max(0, n)
      refine goes Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp) ?_
      simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
      refine ⟨_, rfl, .arr fun ρ h => ?_⟩
      simp [State.assume, I, M, Fact.holds, Dim.ev, Op.ap] at h
      simp [r, Subst.id, subS, Item.sub, Dim.sub, Fact.holds, evS, Item.ev, Dim.ev, Op.ap]
      by_cases h₁ : 0 ≤ ρ.d 1 <;> simp only [h₁, ite_true, ite_false] <;> omega
  · exact .ret rfl (goes_ret Subst.id (fun _ _ => ⟨rfl, rfl⟩) (by simp [padSig])
      (.arr fun ρ _ => rfl))

/-- The whole program is well-typed, so `soundness` applies to it. -/
theorem program_ok : ProgramOk semantic G P := by
  intro f s h
  cases h with
  | zeros => exact zeros_ok
  | cat => exact cat_ok
  | matmul => exact matmul_ok
  | nonzero => exact nonzero_ok
  | stack => exact stack_ok
  | pad => exact pad_ok

/-! ## The loop rule needs its base case

`def pad(x: [n], n: int) -> [n + 1]: assert 0 <= n <= 1; for ...` was accepted
when the guess for iteration 0 was made with n = 1 in scope and not compared with
the value before the loop. For n = 0 the loop doesn't run. -/

def wrongSig : Sig := ⟨1, [.arr [d (v 0)], .int (v 0)],
  [.le (.lit 0) (v 0), .le (v 0) (.lit 1)], 0, [], .arr [d (.bin .add (v 0) (.lit 1))]⟩

/-- pad([], 0) returns [], of shape [0]. -/
theorem pad_run : Steps P (.run padBody (bind [.arr [0], .int 0]) .nil) (.fin (.arr [0])) :=
  .step .seq <| .step (.set rfl) <| .step .skipSeq <| .step .seq <| .step (.set rfl) <|
  .step .skipSeq <| .step .seq <| .step (.loop rfl rfl) <| .step (.iterDone (by decide)) <|
  .step .skipSeq <| .step (.ret rfl) <| .step .retNil .refl

/-- So no solver, and no signatures for the other functions, can type it as that. -/
theorem wrong_untypable (O : Oracle) (G' : Sigs) (hG : G' 11 wrongSig) :
    ¬ ProgramOk O G' P := by
  intro h
  let ρ : Valn := ⟨fun _ => 0, fun _ => []⟩
  obtain ⟨_, _, h⟩ := soundness h (f := 11) hG rfl (ρ := ρ)
    (.cons (by simp [Ty.has, evS, Item.ev, Dim.ev, nats, ρ]) (.cons (by simp [Ty.has, Dim.ev, ρ]) .nil))
    (by simp [wrongSig, Fact.holds, Dim.ev, ρ]) pad_run
  obtain ⟨ρ', ha, _, hv⟩ := h _ rfl
  have h0 : ρ'.d 0 = 0 := ((ha 0 (by simp [wrongSig])).1).symm
  simp [wrongSig, Ty.has, evS, Item.ev, Dim.ev, Op.ap, nats, h0] at hv

/-! ## A guess has no sizes until it's checked

After its first iteration onceBody's x has gone from [1] to [0], which suggests
[1 - i]. The checker assumed 0 <= 1 - (i + 1) of that guess while it checked that
an iteration leads to it, so i = 0, and there it does; and then 0 <= 1 - 2, after
which it could prove anything. `known` gives a sign only to the type of a local,
which has a value. So that step has no derivation, and nor has any other: -/

def onceSig (k : Int) : Sig := ⟨0, [], [], 0, [], .arr [d (.lit k)]⟩

theorem once_run : Steps P (.run onceBody (bind []) .nil) (.fin (.arr [0])) := by
  have z : ∀ n : Nat, (P.prim 0).dom [.int n] ∧ (P.prim 0).out [.int n] (.arr [n]) := by
    intro n; simp [P, zeros, Prim.ofFun]
  refine .step .seq <| .step (.set rfl) <| .step .skipSeq <| .step .seq <| .step (.set rfl) <|
    .step .skipSeq <| .step .seq <| .step (.set rfl) <| .step .skipSeq <| .step .seq <|
    .step (.callPrim rfl rfl (z 1).1 (z 1).2) <| .step .skipSeq <| .step .seq <|
    .step (.loop rfl rfl) <| .step (.iterMore (by decide)) <|
    .step (.callPrim rfl rfl (z 0).1 (z 0).2) <| .step .skipLoop <|
    .step (.iterMore (by decide)) <| .step (.callPrim rfl rfl (z 0).1 (z 0).2) <|
    .step .skipLoop <| .step (.iterDone (by decide)) <| .step .skipSeq <|
    .step (.ret rfl) <| .step .retNil .refl

theorem once_untypable (O : Oracle) (G' : Sigs) (k : Int) (hk : k ≠ 0)
    (hG : G' 12 (onceSig k)) : ¬ ProgramOk O G' P := by
  intro h
  let ρ : Valn := ⟨fun _ => 0, fun _ => []⟩
  obtain ⟨_, _, h⟩ := soundness h (f := 12) hG rfl (ρ := ρ) .nil
    (by simp [onceSig]) once_run
  obtain ⟨ρ', _, _, hv⟩ := h _ rfl
  simp [onceSig, Ty.has, evS, Item.ev, Dim.ev, nats] at hv
  exact hk hv

end ShapeCalculus.Examples
