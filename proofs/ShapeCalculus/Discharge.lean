import ShapeCalculus.Flow

/-!
# Discharging obligations

An obligation is first put in plain integer arithmetic: a list variable's
product, rank, and whether its dims are natural become integer variables. Most
of what's left is then proved here, by normalizing polynomials and rewriting
with the equations among the hypotheses. `leaves` gives what isn't, for a solver.
Everything here is proved sound, and nothing is complete.
-/

namespace ShapeCalculus

/-! ## Plain arithmetic -/

/-- The variables that stand for x, and for the product and rank of the list
variable A. The last is at least 0 if all of A's dims are. -/
def vDim (x : Nat) : Nat := 4 * x
def vProd (A : Nat) : Nat := 4 * A + 1
def vRank (A : Nat) : Nat := 4 * A + 2
def vNat (A : Nat) : Nat := 4 * A + 3

open Classical in
noncomputable def natInt (l : List Int) : Int := if ∀ x ∈ l, 0 ≤ x then 0 else -1

noncomputable def Valn.plain (ρ : Valn) : Valn :=
  ⟨fun k => if k % 4 = 0 then ρ.d (k / 4) else if k % 4 = 1 then iprod (ρ.l (k / 4))
    else if k % 4 = 2 then (ρ.l (k / 4)).length else natInt (ρ.l (k / 4)), fun _ => []⟩

theorem plain_dim (ρ : Valn) (x) : ρ.plain.d (vDim x) = ρ.d x := by
  have h₁ : 4 * x % 4 = 0 := by omega
  have h₂ : 4 * x / 4 = x := by omega
  simp [Valn.plain, vDim, h₁]
theorem plain_prod (ρ : Valn) (x) : ρ.plain.d (vProd x) = iprod (ρ.l x) := by
  have h₁ : (4 * x + 1) % 4 = 1 := by omega
  have h₂ : (4 * x + 1) / 4 = x := by omega
  simp [Valn.plain, vProd, h₁, h₂]
theorem plain_rank (ρ : Valn) (x) : ρ.plain.d (vRank x) = (ρ.l x).length := by
  have h₁ : (4 * x + 2) % 4 = 2 := by omega
  have h₂ : (4 * x + 2) / 4 = x := by omega
  simp [Valn.plain, vRank, h₁, h₂]
theorem plain_nat (ρ : Valn) (x) : ρ.plain.d (vNat x) = natInt (ρ.l x) := by
  have h₁ : (4 * x + 3) % 4 = 3 := by omega
  have h₂ : (4 * x + 3) / 4 = x := by omega
  simp [Valn.plain, vNat, h₁, h₂]

theorem natInt_nonneg {l} : 0 ≤ natInt l ↔ ∀ x ∈ l, 0 ≤ x := by
  unfold natInt; split <;> simp_all

def Dim.plain : Dim → Dim
  | .var x => .var (vDim x)
  | .lit k => .lit k
  | .bin o a b => .bin o a.plain b.plain
  | .prod A => .var (vProd A)
  | .rank A => .var (vRank A)

theorem Dim.plain_ev (ρ : Valn) (e : Dim) : e.plain.ev ρ.plain = e.ev ρ := by
  induction e with
  | var x => exact plain_dim ρ x
  | lit k => rfl
  | bin o a b iha ihb => simp only [Dim.plain, Dim.ev, iha, ihb]
  | prod A => exact plain_prod ρ A
  | rank A => exact plain_rank ρ A

/-- True. -/
def Fact.tt : Fact := .eq (.lit 0) (.lit 0)

def plainNat : Shape → Fact
  | [] => .tt
  | .dim e :: s => .and (.le (.lit 0) e.plain) (plainNat s)
  | .lst A :: s => .and (.le (.lit 0) (.var (vNat A))) (plainNat s)

theorem plainNat_holds (ρ : Valn) (s : Shape) :
    (plainNat s).holds ρ.plain ↔ (Fact.nneg s).holds ρ := by
  induction s with
  | nil => simp [plainNat, Fact.tt, Fact.holds, evS]
  | cons i s ih =>
    simp only [Fact.holds] at ih
    cases i with
    | dim e =>
      simp only [plainNat, Fact.holds, ih, Dim.plain_ev, evS, Item.ev]
      simp [Dim.ev]
    | lst A =>
      simp only [plainNat, Fact.holds, ih, evS, Item.ev, List.mem_append]
      show 0 ≤ ρ.plain.d (vNat A) ∧ _ ↔ _
      rw [plain_nat, natInt_nonneg]
      constructor
      · exact fun ⟨h, h'⟩ x hx => hx.elim (h x) (h' x)
      · exact fun h => ⟨fun x hx => h x (.inl hx), fun x hx => h x (.inr hx)⟩

def Fact.plain : Fact → Option Fact
  | .ff => some .ff
  | .le a b => some (.le a.plain b.plain)
  | .lt a b => some (.lt a.plain b.plain)
  | .eq a b => some (.eq a.plain b.plain)
  | .seq _ _ => none
  | .nneg s => some (plainNat s)
  | .not p => p.plain.map .not
  | .and p q => bothF .and p.plain q.plain
  | .or p q => bothF .or p.plain q.plain
  | .imp p q => bothF .imp p.plain q.plain

theorem Fact.plain_holds (ρ : Valn) {p q : Fact} (h : p.plain = some q) :
    q.holds ρ.plain ↔ p.holds ρ := by
  have two : ∀ {f : Fact → Fact → Fact} {a b c : Option Fact}, bothF f a b = c → ∀ q, c = some q →
      ∃ x y, a = some x ∧ b = some y ∧ q = f x y := by
    intro f a b c h q hq
    unfold bothF at h
    split at h
    · subst hq; cases h; exact ⟨_, _, rfl, rfl, rfl⟩
    · subst h; cases hq
  induction p generalizing q with
  | ff => cases h; exact Iff.rfl
  | le a b | lt a b | eq a b => cases h; simp only [Fact.holds, Dim.plain_ev]
  | seq => cases h
  | nneg s => cases h; exact plainNat_holds ρ s
  | not p ih =>
    simp only [Fact.plain, Option.map_eq_some_iff] at h
    obtain ⟨x, hx, rfl⟩ := h
    simp only [Fact.holds, ih hx]
  | and p q ihp ihq | or p q ihp ihq | imp p q ihp ihq =>
    obtain ⟨x, y, hx, hy, rfl⟩ := two rfl _ h
    simp only [Fact.holds, ihp hx, ihq hy]

/-! ### What's known of a product and a rank -/

def Dim.lists : Dim → List Nat
  | .bin _ a b => a.lists ++ b.lists
  | .prod A | .rank A => [A]
  | _ => []

def Fact.lists : Fact → List Nat
  | .ff => []
  | .le a b | .lt a b | .eq a b => a.lists ++ b.lists
  | .seq _ _ => []
  | .nneg s => s.flatMap fun | .dim e => e.lists | .lst A => [A]
  | .not p => p.lists
  | .and p q | .or p q | .imp p q => p.lists ++ q.lists

def aboutList (A : Nat) : List Fact :=
  [.le (.lit 0) (.var (vRank A)),
   .imp (.eq (.var (vRank A)) (.lit 0)) (.eq (.var (vProd A)) (.lit 1)),
   .imp (.le (.lit 0) (.var (vNat A))) (.le (.lit 0) (.var (vProd A)))]

theorem iprod_nonneg {l : List Int} (h : ∀ x ∈ l, 0 ≤ x) : 0 ≤ iprod l := by
  induction l with
  | nil => simp [iprod]
  | cons x l ih =>
    exact Int.mul_nonneg (h x (List.mem_cons_self ..))
      (ih fun y hy => h y (List.mem_cons_of_mem _ hy))

theorem aboutList_holds (ρ : Valn) (A) : ∀ φ ∈ aboutList A, φ.holds ρ.plain := by
  intro φ hφ
  simp only [aboutList, List.mem_cons, List.not_mem_nil, or_false] at hφ
  rcases hφ with rfl | rfl | rfl <;>
    simp only [Fact.holds, Dim.ev, plain_rank, plain_prod, plain_nat]
  · omega
  · intro h
    have : ρ.l A = [] := List.length_eq_zero_iff.1 (by omega)
    simp [this, iprod]
  · rw [natInt_nonneg]; exact iprod_nonneg

/-- The obligation in plain arithmetic. A hyp that can't be put so is dropped. -/
def Obl.plain (o : Obl) : Option Obl :=
  o.goal.plain.map fun g =>
    ⟨o.hyps.filterMap Fact.plain ++
      (((o.goal :: o.hyps).flatMap Fact.lists).eraseDups.flatMap aboutList), g⟩

theorem Obl.plain_sound {o o' : Obl} (h : o.plain = some o') (hv : o'.valid) : o.valid := by
  simp only [Obl.plain, Option.map_eq_some_iff] at h
  obtain ⟨g, hg, rfl⟩ := h
  intro ρ hρ
  refine (Fact.plain_holds ρ hg).1 (hv ρ.plain fun ψ hψ => ?_)
  rcases List.mem_append.1 hψ with hψ | hψ
  · obtain ⟨φ, hφ, h⟩ := List.mem_filterMap.1 hψ
    exact (Fact.plain_holds ρ h).2 (hρ φ hφ)
  · obtain ⟨A, _, h⟩ := List.mem_flatMap.1 hψ
    exact aboutList_holds ρ A ψ h

/-! ## Polynomials -/

/-- A sum of products: each term is a number and the factors it's multiplied by. -/
abbrev Poly := List (Int × List Dim)

def evM (ρ : Valn) : List Dim → Int
  | [] => 1
  | a :: m => a.ev ρ * evM ρ m

def evP (ρ : Valn) : Poly → Int
  | [] => 0
  | (k, m) :: p => k * evM ρ m + evP ρ p

def insM (a : Dim) : List Dim → List Dim
  | [] => [a]
  | b :: m => if compare a b == .gt then b :: insM a m else a :: b :: m

theorem insM_ev (ρ a m) : evM ρ (insM a m) = a.ev ρ * evM ρ m := by
  induction m with
  | nil => rfl
  | cons b m ih =>
    simp only [insM]
    split
    · simp only [evM, ih]; exact Int.mul_left_comm ..
    · rfl

def mulM (m m' : List Dim) : List Dim := m.foldr insM m'

theorem mulM_ev (ρ m m') : evM ρ (mulM m m') = evM ρ m * evM ρ m' := by
  induction m with
  | nil => simp [mulM, evM]
  | cons a m ih =>
    show evM ρ (insM a (mulM m m')) = _
    rw [insM_ev, ih, evM, Int.mul_assoc]

def insP (k : Int) (m : List Dim) : Poly → Poly
  | [] => if k = 0 then [] else [(k, m)]
  | (k', m') :: p =>
    if m = m' then if k + k' = 0 then p else (k + k', m) :: p
    else if compare m m' == .gt then (k', m') :: insP k m p
    else if k = 0 then (k', m') :: p else (k, m) :: (k', m') :: p

theorem insP_ev (ρ k m p) : evP ρ (insP k m p) = k * evM ρ m + evP ρ p := by
  induction p with
  | nil => simp only [insP]; split <;> simp_all [evP]
  | cons t p ih =>
    obtain ⟨k', m'⟩ := t
    simp only [insP]
    split
    · rename_i h; subst h
      have h₂ : (k + k') * evM ρ m = k * evM ρ m + k' * evM ρ m := Int.add_mul ..
      split
      · rename_i h; rw [h] at h₂; simp only [evP]; omega
      · simp only [evP]; omega
    · split
      · simp only [evP, ih]; omega
      · split
        · rename_i h; simp only [evP, h]; omega
        · rfl

def addP (p q : Poly) : Poly := p.foldr (fun t r => insP t.1 t.2 r) q

theorem addP_ev (ρ p q) : evP ρ (addP p q) = evP ρ p + evP ρ q := by
  induction p with
  | nil => simp [addP, evP]
  | cons t p ih =>
    show evP ρ (insP t.1 t.2 (addP p q)) = _
    rw [insP_ev, ih]; simp only [evP]; omega

/-- p times k and the factors m. -/
def scaleP (k : Int) (m : List Dim) (p : Poly) : Poly :=
  p.foldr (fun t r => insP (k * t.1) (mulM m t.2) r) []

theorem scaleP_ev (ρ k m p) : evP ρ (scaleP k m p) = k * evM ρ m * evP ρ p := by
  induction p with
  | nil => simp [scaleP, evP]
  | cons t p ih =>
    show evP ρ (insP (k * t.1) (mulM m t.2) (scaleP k m p)) = _
    rw [insP_ev, ih, mulM_ev]
    simp only [evP, Int.mul_add]
    congr 1
    rw [Int.mul_assoc, Int.mul_assoc, Int.mul_left_comm t.1]

def mulP (p q : Poly) : Poly := p.foldr (fun t r => addP (scaleP t.1 t.2 q) r) []

theorem mulP_ev (ρ p q) : evP ρ (mulP p q) = evP ρ p * evP ρ q := by
  induction p with
  | nil => simp [mulP, evP]
  | cons t p ih =>
    show evP ρ (addP (scaleP t.1 t.2 q) (mulP p q)) = _
    rw [addP_ev, ih, scaleP_ev]; simp only [evP, Int.add_mul]

def constP (k : Int) : Poly := if k = 0 then [] else [(k, [])]

theorem constP_ev (ρ k) : evP ρ (constP k) = k := by
  unfold constP; split <;> simp_all [evP, evM]

def monoE : List Dim → Dim
  | [] => .lit 1
  | [a] => a
  | a :: m => .bin .mul a (monoE m)

theorem monoE_ev (ρ m) : (monoE m).ev ρ = evM ρ m := by
  induction m with
  | nil => rfl
  | cons a m ih =>
    cases m with
    | nil => simp [monoE, evM]
    | cons b m => simp only [monoE, Dim.ev, Op.ap, ih, evM]

def termE (k : Int) (m : List Dim) : Dim :=
  if m = [] then .lit k else if k = 1 then monoE m else .bin .mul (.lit k) (monoE m)

theorem termE_ev (ρ k m) : (termE k m).ev ρ = k * evM ρ m := by
  unfold termE
  split
  · rename_i h; subst h; simp [Dim.ev, evM]
  · split
    · rename_i h; subst h; simp [monoE_ev]
    · simp [Dim.ev, Op.ap, monoE_ev]

def Poly.dim : Poly → Dim
  | [] => .lit 0
  | [(k, m)] => termE k m
  | (k, m) :: p => .bin .add (termE k m) (Poly.dim p)

theorem Poly.dim_ev (ρ : Valn) (p : Poly) : p.dim.ev ρ = evP ρ p := by
  induction p with
  | nil => rfl
  | cons t p ih =>
    obtain ⟨k, m⟩ := t
    cases p with
    | nil => simp [Poly.dim, termE_ev, evP]
    | cons u p => simp only [Poly.dim, Dim.ev, Op.ap, ih, termE_ev, evP]

/-- The number that p is, if it has no factors. -/
def Poly.num : Poly → Option Int
  | [] => some 0
  | [(k, [])] => some k
  | _ => none

theorem Poly.num_ev (ρ : Valn) {p : Poly} {k} (h : p.num = some k) : evP ρ p = k := by
  unfold Poly.num at h
  split at h <;> simp_all [evP, evM]

/-- a op b, where op isn't +, - or *. -/
def opP (o : Op) (p q : Poly) : Poly :=
  match p.num, q.num with
  | some a, some b => constP (o.ap a b)
  | _, _ => [(1, [.bin o p.dim q.dim])]

theorem opP_ev (ρ o p q) : evP ρ (opP o p q) = o.ap (evP ρ p) (evP ρ q) := by
  unfold opP
  split
  · rename_i a b ha hb; rw [constP_ev, Poly.num_ev ρ ha, Poly.num_ev ρ hb]
  · simp [evP, evM, Dim.ev, Poly.dim_ev]

def Dim.poly : Dim → Poly
  | .lit k => constP k
  | .bin .add a b => addP a.poly b.poly
  | .bin .sub a b => addP a.poly (scaleP (-1) [] b.poly)
  | .bin .mul a b => mulP a.poly b.poly
  | .bin o a b => opP o a.poly b.poly
  | e => [(1, [e])]

theorem Dim.poly_ev (ρ : Valn) (e : Dim) : evP ρ e.poly = e.ev ρ := by
  induction e with
  | var x => simp [Dim.poly, evP, evM]
  | lit k => simp [Dim.poly, constP_ev, Dim.ev]
  | prod A => simp [Dim.poly, evP, evM]
  | rank A => simp [Dim.poly, evP, evM]
  | bin o a b iha ihb =>
    cases o <;> simp only [Dim.poly, addP_ev, mulP_ev, scaleP_ev, opP_ev, iha, ihb, Dim.ev, Op.ap, evM]
    omega

/-! ## Entailment -/

/-- Replaces variables by what they equal. -/
def Dim.rw (E : List (Nat × Dim)) : Dim → Dim
  | .var x => (E.lookup x).getD (.var x)
  | .bin o a b => .bin o (a.rw E) (b.rw E)
  | e => e

theorem lookup_mem {E : List (Nat × Dim)} {x e} (h : E.lookup x = some e) : (x, e) ∈ E := by
  induction E with
  | nil => simp at h
  | cons p E ih =>
    obtain ⟨y, e'⟩ := p
    simp only [List.lookup] at h
    split at h
    · rename_i hx; cases h; rw [eq_of_beq hx]; exact List.mem_cons_self ..
    · exact List.mem_cons_of_mem _ (ih h)

def EqsHold (ρ : Valn) (E : List (Nat × Dim)) : Prop := ∀ p ∈ E, ρ.d p.1 = p.2.ev ρ

theorem Dim.rw_ev {ρ : Valn} {E} (h : EqsHold ρ E) (e : Dim) : (e.rw E).ev ρ = e.ev ρ := by
  induction e with
  | var x =>
    simp only [Dim.rw]
    cases hx : E.lookup x with
    | none => rfl
    | some e => exact (h _ (lookup_mem hx)).symm
  | bin o a b iha ihb => simp only [Dim.rw, Dim.ev, iha, ihb]
  | _ => rfl

/-- e's normal form, given equations. n bounds how often they're used. -/
def simp (E : List (Nat × Dim)) : Nat → Dim → Poly
  | 0, e => e.poly
  | n + 1, e =>
    let e' := e.rw E
    if e' = e then e.poly else simp E n e'.poly.dim

theorem simp_ev {ρ : Valn} {E} (h : EqsHold ρ E) : ∀ n e, evP ρ (simp E n e) = e.ev ρ
  | 0, e => Dim.poly_ev ρ e
  | n + 1, e => by
    simp only [simp]
    split
    · exact Dim.poly_ev ρ e
    · rw [simp_ev h n, Poly.dim_ev, Dim.poly_ev, Dim.rw_ev h]

def Fact.flat : Fact → List Fact
  | .and p q => p.flat ++ q.flat
  | .not (.le a b) => [.lt b a]
  | .not (.lt a b) => [.le b a]
  | .not (.not p) => [p]
  | p => [p]

theorem Fact.flat_holds {ρ : Valn} {p : Fact} (h : p.holds ρ) : ∀ q ∈ p.flat, q.holds ρ := by
  induction p with
  | and p q ihp ihq =>
    intro r hr
    exact (List.mem_append.1 hr).elim (ihp h.1 r) (ihq h.2 r)
  | not p ih =>
    intro r hr
    cases p <;> simp only [Fact.flat, List.mem_singleton] at hr <;> subst hr <;>
      simp only [Fact.holds] at h ⊢ <;> first | exact h | omega | exact Classical.not_not.1 h
  | _ => intro r hr; simp only [Fact.flat, List.mem_singleton] at hr; subst hr; exact h

def Dim.mentions (x : Nat) : Dim → Bool
  | .var y => x == y
  | .bin _ a b => a.mentions x || b.mentions x
  | _ => false

/-- The equations among the hyps, as what a variable equals. A variable is
rewritten to one with a smaller number. -/
def eqs : List Fact → List (Nat × Dim)
  | [] => []
  | .eq (.var x) (.var y) :: H =>
    if x = y then eqs H else if x < y then (y, .var x) :: eqs H else (x, .var y) :: eqs H
  | .eq (.var x) e :: H => if e.mentions x then eqs H else (x, e) :: eqs H
  | .eq e (.var x) :: H => if e.mentions x then eqs H else (x, e) :: eqs H
  | _ :: H => eqs H

theorem eqs_hold {ρ : Valn} {H : List Fact} (h : ∀ ψ ∈ H, ψ.holds ρ) : EqsHold ρ (eqs H) := by
  induction H using eqs.induct with
  | case1 => simp [eqs, EqsHold]
  | _ =>
    rename_i ih
    have h' := ih fun ψ hψ => h ψ (List.mem_cons_of_mem _ hψ)
    have h₀ := h _ (List.mem_cons_self ..)
    simp_all only [eqs]
    all_goals first
      | exact h'
      | (intro p hp
         simp only [Fact.holds, Dim.ev] at h₀
         repeat' split at hp
         all_goals first
           | exact h' p hp
           | (rcases List.mem_cons.1 hp with rfl | hp
              · simp only [Dim.ev]; first | exact h₀ | exact h₀.symm
              · exact h' p hp))

/-- The factor a is at least 0 where the facts H hold. -/
def natural (H : List Fact) (a : Dim) : Bool :=
  H.any fun
    | .le (.lit k) b => decide (0 ≤ k) && decide (a = b)
    | .lt (.lit k) b => decide (-1 ≤ k) && decide (a = b)
    | _ => false

theorem natural_sound {ρ : Valn} {H a} (h : ∀ ψ ∈ H, ψ.holds ρ) (ha : natural H a = true) :
    0 ≤ a.ev ρ := by
  simp only [natural, List.any_eq_true] at ha
  obtain ⟨φ, hφ, ha⟩ := ha
  have := h φ hφ
  split at ha <;> try simp only [Bool.and_eq_true, decide_eq_true_eq] at ha
  · obtain ⟨h₁, rfl⟩ := ha; simp only [Fact.holds, Dim.ev] at this; omega
  · obtain ⟨h₁, rfl⟩ := ha; simp only [Fact.holds, Dim.ev] at this; omega
  · cases ha

/-- p is at least 0, since each of its terms is. -/
def nonneg (H : List Fact) (p : Poly) : Bool :=
  p.all fun t => decide (0 ≤ t.1) && t.2.all (natural H)

theorem nonneg_sound {ρ : Valn} {H p} (h : ∀ ψ ∈ H, ψ.holds ρ) (hp : nonneg H p = true) :
    0 ≤ evP ρ p := by
  induction p with
  | nil => exact Int.le_refl _
  | cons t p ih =>
    simp only [nonneg, List.all_cons, Bool.and_eq_true, decide_eq_true_eq] at hp ih
    have hm : 0 ≤ evM ρ t.2 := by
      have := hp.1.2
      generalize t.2 = m at this
      induction m with
      | nil => simp [evM]
      | cons a m ihm =>
        simp only [List.all_cons, Bool.and_eq_true] at this
        exact Int.mul_nonneg (natural_sound h this.1) (ihm this.2)
    have := Int.mul_nonneg hp.1.1 hm
    have := ih hp.2
    simp only [evP]; omega

def depth : Nat := 12

def diff (E : List (Nat × Dim)) (a b : Dim) : Poly := simp E depth (.bin .sub a b)

theorem diff_ev {ρ : Valn} {E} (h : EqsHold ρ E) (a b) :
    evP ρ (diff E a b) = a.ev ρ - b.ev ρ := simp_ev h ..

/-- p ≥ 0, by itself or since it's at least some hyp's b - a. -/
def atLeast (H : List Fact) (E : List (Nat × Dim)) (p : Poly) : Bool :=
  nonneg H p || H.any fun
    | .le a b => nonneg H (addP p (diff E a b))
    | .lt a b => nonneg H (addP p (addP (diff E a b) (constP 1)))
    | _ => false

theorem atLeast_sound {ρ : Valn} {H E p} (h : ∀ ψ ∈ H, ψ.holds ρ) (hE : EqsHold ρ E)
    (hp : atLeast H E p = true) : 0 ≤ evP ρ p := by
  simp only [atLeast, Bool.or_eq_true, List.any_eq_true] at hp
  rcases hp with hp | ⟨φ, hφ, hp⟩
  · exact nonneg_sound h hp
  · have h₀ := h φ hφ
    split at hp
    · have := nonneg_sound h hp
      rw [addP_ev, diff_ev hE] at this
      simp only [Fact.holds] at h₀; omega
    · have := nonneg_sound h hp
      rw [addP_ev, addP_ev, diff_ev hE, constP_ev] at this
      simp only [Fact.holds] at h₀; omega
    · cases hp

/-- The fact can't hold: it's a false statement about numbers. -/
def absurdF (E : List (Nat × Dim)) : Fact → Bool
  | .ff => true
  | .eq a b => match (diff E a b).num with | some k => decide (k ≠ 0) | none => false
  | .le a b => match (diff E a b).num with | some k => decide (0 < k) | none => false
  | .lt a b => match (diff E a b).num with | some k => decide (0 ≤ k) | none => false
  | .not (.eq a b) => match (diff E a b).num with | some k => decide (k = 0) | none => false
  | _ => false

theorem absurdF_sound {ρ : Valn} {E φ} (hE : EqsHold ρ E) (h : absurdF E φ = true) :
    ¬ φ.holds ρ := by
  unfold absurdF at h
  split at h
  · exact id
  all_goals first
    | (split at h
       · rename_i k hk
         have := Poly.num_ev ρ hk
         rw [diff_ev hE] at this
         simp only [decide_eq_true_eq] at h
         simp only [Fact.holds]; omega
       · cases h)
    | cases h

/-- H, whose equations are E, gives the fact. The hyps in N haven't been looked at
for a contradiction. -/
def entails (H : List Fact) (E : List (Nat × Dim)) : Fact → Bool
  | .ff => H.any (absurdF E)
  | .eq a b => diff E a b == []
  | .le a b => atLeast H E (diff E b a)
  | .lt a b => atLeast H E (diff E b (.bin .add a (.lit 1)))
  | .and p q => entails H E p && entails H E q
  | .or p q => entails H E p || entails H E q
  | .imp p q =>
    let H' := p.flat ++ H
    let E' := eqs H'
    p.flat.any (absurdF E') || p.flat.any (absurdF E) || q ∈ H || entails H' E' q
  | .not (.le a b) => atLeast H E (diff E a (.bin .add b (.lit 1)))
  | .not (.lt a b) => atLeast H E (diff E a b)
  | .not (.eq a b) => match (diff E a b).num with | some k => decide (k ≠ 0) | none => false
  | _ => false

theorem entails_sound {ρ : Valn} {φ : Fact} : ∀ {H E}, (∀ ψ ∈ H, ψ.holds ρ) → EqsHold ρ E →
    entails H E φ = true → φ.holds ρ := by
  induction φ with
  | ff =>
    intro H E h hE he
    simp only [entails, List.any_eq_true] at he
    obtain ⟨φ, hφ, he⟩ := he
    exact absurdF_sound hE he (h φ hφ)
  | eq a b =>
    intro H E h hE he
    have := diff_ev hE a b
    simp only [entails, beq_iff_eq] at he
    rw [he] at this; simp only [evP] at this; simp only [Fact.holds]; omega
  | le a b =>
    intro H E h hE he
    have := atLeast_sound h hE he
    rw [diff_ev hE] at this; simp only [Fact.holds]; omega
  | lt a b =>
    intro H E h hE he
    have := atLeast_sound h hE he
    rw [diff_ev hE] at this; simp only [Dim.ev, Op.ap] at this; simp only [Fact.holds]; omega
  | and p q ihp ihq =>
    intro H E h hE he
    simp only [entails, Bool.and_eq_true] at he
    exact ⟨ihp h hE he.1, ihq h hE he.2⟩
  | or p q ihp ihq =>
    intro H E h hE he
    simp only [entails, Bool.or_eq_true] at he
    exact he.imp (ihp h hE) (ihq h hE)
  | imp p q _ ihq =>
    intro H E h hE he hp
    have hf := Fact.flat_holds hp
    have h' : ∀ ψ ∈ p.flat ++ H, ψ.holds ρ := fun ψ hψ =>
      (List.mem_append.1 hψ).elim (hf ψ) (h ψ)
    simp only [entails, Bool.or_eq_true, List.any_eq_true, decide_eq_true_eq] at he
    rcases he with ((⟨φ, hφ, he⟩ | ⟨φ, hφ, he⟩) | he) | he
    · exact (absurdF_sound (eqs_hold h') he (hf φ hφ)).elim
    · exact (absurdF_sound hE he (hf φ hφ)).elim
    · exact h q he
    · exact ihq h' (eqs_hold h') he
  | not p _ =>
    intro H E h hE he
    cases p <;> simp only [entails] at he
    case le a b =>
      have := atLeast_sound h hE he
      rw [diff_ev hE] at this; simp only [Dim.ev, Op.ap] at this; simp only [Fact.holds]; omega
    case lt a b =>
      have := atLeast_sound h hE he
      rw [diff_ev hE] at this; simp only [Fact.holds]; omega
    case eq a b =>
      split at he
      · rename_i k hk
        have := Poly.num_ev ρ hk
        rw [diff_ev hE] at this
        simp only [decide_eq_true_eq] at he
        simp only [Fact.holds]; omega
      · cases he
    all_goals cases he
  | seq | nneg => intro H E _ _ he; simp [entails] at he

/-- What's left of an obligation for a solver, in plain arithmetic: nothing if it's
proved here. It's none for a goal that has no plain form. -/
def Obl.leaves (o : Obl) : Option (List Obl) :=
  match o.plain with
  | none => none
  | some o' =>
    let H := o'.hyps.flatMap Fact.flat
    let E := eqs H
    if o'.goal ∈ H || entails H E o'.goal || H.any (absurdF E) then some []
    else some [⟨H, o'.goal⟩]

theorem leaves_sound {o : Obl} {l} (h : o.leaves = some l) (hv : Valid l) : o.valid := by
  unfold Obl.leaves at h
  split at h
  · cases h
  · rename_i o' ho
    refine Obl.plain_sound ho fun ρ hρ => ?_
    have hH : ∀ ψ ∈ o'.hyps.flatMap Fact.flat, ψ.holds ρ := by
      intro ψ hψ
      obtain ⟨φ, hφ, hψ⟩ := List.mem_flatMap.1 hψ
      exact Fact.flat_holds (hρ φ hφ) ψ hψ
    simp only at h
    split at h
    · rename_i he
      simp only [Bool.or_eq_true,
        decide_eq_true_eq, List.any_eq_true] at he
      rcases he with (he | he) | ⟨φ, hφ, he⟩
      · exact hH _ he
      · exact entails_sound hH (eqs_hold hH) he
      · exact (absurdF_sound (eqs_hold hH) he (hH φ hφ)).elim
    · cases h
      exact hv _ (List.mem_singleton.2 rfl) ρ hH

/-! ## Easier questions

A solver may give up on an obligation that it finds the answer to when there's less of
it. Each of these is enough for the obligation it's made from. -/

/-- Only the hyps that keep says to. -/
def Obl.only (keep : Fact → Bool) (o : Obl) : Obl := ⟨o.hyps.filter keep, o.goal⟩

theorem Obl.only_sound {keep} {o : Obl} (h : (o.only keep).valid) : o.valid := fun ρ hρ =>
  h ρ fun φ hφ => hρ φ (List.mem_filter.1 hφ).1

/-- The factors of a product. -/
def Dim.facs : Dim → List Dim
  | .bin .mul a b => a.facs ++ b.facs
  | .lit 1 => []
  | e => [e]

theorem evM_append (ρ : Valn) (l m : List Dim) : evM ρ (l ++ m) = evM ρ l * evM ρ m := by
  induction l with
  | nil => simp [evM]
  | cons a l ih => simp only [List.cons_append, evM, ih, Int.mul_assoc]

theorem Dim.facs_ev (ρ : Valn) (e : Dim) : evM ρ e.facs = e.ev ρ := by
  fun_induction Dim.facs e with
  | case1 a b iha ihb => rw [evM_append, iha, ihb]; rfl
  | case2 => simp [evM, Dim.ev]
  | case3 e => simp [evM]

/-- a * b = c * d, from a = c and b = d. -/
def Obl.factors (o : Obl) : Option (List Obl) :=
  match o.goal with
  | .eq a b =>
    if a.facs.length = b.facs.length ∧ 1 < a.facs.length then
      some ((a.facs.zip b.facs).map fun p => ⟨o.hyps, .eq p.1 p.2⟩)
    else none
  | _ => none

theorem evM_zip {ρ : Valn} : ∀ {l m : List Dim}, l.length = m.length →
    (∀ p ∈ l.zip m, p.1.ev ρ = p.2.ev ρ) → evM ρ l = evM ρ m
  | [], [], _, _ => rfl
  | a :: l, b :: m, hl, h => by
    simp only [List.length_cons, Nat.add_right_cancel_iff] at hl
    simp only [List.zip_cons_cons, List.mem_cons, forall_eq_or_imp] at h
    simp only [evM, h.1, evM_zip hl h.2]

theorem Obl.factors_sound {o : Obl} {l} (h : o.factors = some l) (hv : Valid l) : o.valid := by
  unfold Obl.factors at h
  split at h
  · rename_i a b hg
    split at h
    · rename_i hl
      cases h
      intro ρ hρ
      rw [hg]
      simp only [Fact.holds]
      rw [← a.facs_ev, ← b.facs_ev]
      exact evM_zip hl.1 fun p hp => hv _ (List.mem_map.2 ⟨p, hp, rfl⟩) ρ hρ
    · cases h
  · cases h

/-- Takes out the factors that both have. -/
def uncommon : List Dim → List Dim → List Dim × List Dim
  | [], m => ([], m)
  | a :: l, m =>
    if a ∈ m then uncommon l (m.erase a)
    else let (l, m) := uncommon l m; (a :: l, m)

theorem evM_erase (ρ : Valn) {a : Dim} : ∀ {m : List Dim}, a ∈ m →
    evM ρ m = a.ev ρ * evM ρ (m.erase a)
  | b :: m, h => by
    by_cases hb : b = a
    · subst hb; simp [evM]
    · have h' : a ∈ m := (List.mem_cons.1 h).resolve_left fun e => hb e.symm
      rw [List.erase_cons_tail (by simpa using hb)]
      simp only [evM, evM_erase ρ h']
      exact Int.mul_left_comm ..

theorem uncommon_ev (ρ : Valn) : ∀ l m : List Dim, ∃ c,
    evM ρ l = c * evM ρ (uncommon l m).1 ∧ evM ρ m = c * evM ρ (uncommon l m).2
  | [], m => ⟨1, by simp [uncommon]⟩
  | a :: l, m => by
    simp only [uncommon]
    split
    · rename_i h
      obtain ⟨c, h₁, h₂⟩ := uncommon_ev ρ l (m.erase a)
      exact ⟨a.ev ρ * c, by rw [evM, h₁, Int.mul_assoc], by rw [evM_erase ρ h, h₂, Int.mul_assoc]⟩
    · obtain ⟨c, h₁, h₂⟩ := uncommon_ev ρ l m
      exact ⟨c, by simp only [evM, h₁]; exact Int.mul_left_comm .., h₂⟩

/-- a * b = a * c, from b = c. -/
def Obl.cancel (o : Obl) : Obl :=
  match o.goal with
  | .eq a b => let p := uncommon a.facs b.facs; ⟨o.hyps, .eq (monoE p.1) (monoE p.2)⟩
  | _ => o

theorem Obl.cancel_sound {o : Obl} (h : o.cancel.valid) : o.valid := by
  unfold Obl.cancel at h
  split at h
  · rename_i a b hg
    intro ρ hρ
    have := h ρ hρ
    simp only [Fact.holds, monoE_ev] at this
    obtain ⟨c, h₁, h₂⟩ := uncommon_ev ρ a.facs b.facs
    rw [hg]
    simp only [Fact.holds]
    rw [← a.facs_ev, ← b.facs_ev, h₁, h₂, this]
  · exact h

/-- a / n is q, if q is right. It's true whatever q is. -/
def quotient (a n q : Dim) : Fact :=
  let nq := Dim.bin .mul n q
  .imp (.lt (.lit 0) n) (.imp (.le nq a) (.imp (.lt a (.bin .add nq n)) (.eq (.bin .div a n) q)))

theorem quotient_holds (ρ : Valn) (a n q : Dim) : (quotient a n q).holds ρ := by
  simp only [quotient, Fact.holds, Dim.ev, Op.ap]
  intro hn h₁ h₂
  have h₃ : a.ev ρ < (q.ev ρ + 1) * n.ev ρ := by rw [Int.add_mul, Int.mul_comm]; omega
  have h₄ : q.ev ρ * n.ev ρ ≤ a.ev ρ := by rw [Int.mul_comm]; exact h₁
  have := Int.le_ediv_of_mul_le hn h₄
  have := Int.ediv_lt_of_lt_mul hn h₃
  omega

/-- The obligation, with what guess says its quotients are. -/
def Obl.quotients (guess : Obl → List (Dim × Dim × Dim)) (o : Obl) : Obl :=
  ⟨(guess o).map (fun (a, n, q) => quotient a n q) ++ o.hyps, o.goal⟩

theorem Obl.quotients_sound {guess} {o : Obl} (h : (o.quotients guess).valid) : o.valid :=
  fun ρ hρ => h ρ fun φ hφ => by
    rcases List.mem_append.1 hφ with hφ | hφ
    · obtain ⟨⟨a, n, q⟩, _, rfl⟩ := List.mem_map.1 hφ
      exact quotient_holds ρ a n q
    · exact hρ φ hφ

/-- What may be asked instead of an obligation: all of any one of these. near says
which hyps to keep for a goal, and guess what the quotients in one are. Neither is
trusted. -/
def Obl.tries (near : Obl → Fact → Bool) (guess : Obl → List (Dim × Dim × Dim)) (o : Obl) :
    List (List Obl) :=
  let close (o : Obl) : Obl := o.only (near o)
  [close o] :: [o.cancel.quotients guess] :: match o.factors with
    | some l => [l.map close, l]
    | none => []

theorem Obl.tries_sound {near guess} {o : Obl} {l} (h : l ∈ o.tries near guess) (hv : Valid l) :
    o.valid := by
  simp only [Obl.tries, List.mem_cons] at h
  rcases h with rfl | rfl | h
  · exact Obl.only_sound (hv _ (List.mem_singleton.2 rfl))
  · exact Obl.cancel_sound (Obl.quotients_sound (hv _ (List.mem_singleton.2 rfl)))
  · split at h
    · rename_i m hm
      simp only [List.mem_cons, List.not_mem_nil, or_false] at h
      rcases h with rfl | rfl
      · exact Obl.factors_sound hm fun p hp => Obl.only_sound (hv _ (List.mem_map.2 ⟨p, hp, rfl⟩))
      · exact Obl.factors_sound hm hv
    · cases h

/-! ## The whole check -/

/-- Checks a body, given hints. The result is what a solver still has to show, and
the number of obligations there were. -/
def confirm {κ : Type} (g : Guess κ) (inst : Nat → κ → Option Sig) (s : Sig) (body : Cmd)
    (hs : List Hint) : Except String (List Obl × Nat) := do
  let os ← checkFn g inst s body hs
  let ls ← need (os.mapM Obl.leaves) "a goal about whole shapes"
  return (ls.flatten, os.length)

theorem mapM_sound : ∀ {os : List Obl} {ls : List (List Obl)}, os.mapM Obl.leaves = some ls →
    Valid ls.flatten → Valid os
  | [], _, _, _ => by simp [Valid]
  | o :: os, ls, h, hv => by
    simp only [List.mapM_cons, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at h
    obtain ⟨l, hl, ls', hls, rfl⟩ := h
    rw [List.flatten_cons] at hv
    intro o' ho'
    rcases List.mem_cons.1 ho' with rfl | ho'
    · exact leaves_sound hl hv.left
    · exact mapM_sound hls hv.right o' ho'

/-- **A yes for one function.** If `confirm` accepts a body, whatever the guesses and
the hints, and what it leaves is valid, then the body has its signature. -/
theorem confirm_sound {κ : Type} {g : Guess κ} {inst s body hs ls n}
    (h : confirm g inst s body hs = .ok (ls, n)) (hv : Valid ls) :
    Typed semantic (fun f s => ∃ k, inst f k = some s) s.entry body s.exit := by
  simp only [confirm, bind_ok, need_ok, pure_ok, Prod.mk.injEq] at h
  obtain ⟨os, ho, ls', hl, rfl, _⟩ := h
  exact checkFn_sound ho (mapM_sound hl hv)

/-- **A yes for a program.** Say the functions with bodies each have one signature, at
which `confirm` accepts their bodies and what it leaves is valid, and the others behave
as their signatures say. Then a call that a signature allows never reaches a shape
error, and what it returns is in the signature's return type. -/
theorem confirmed {κ : Type} {inst : Nat → κ → Option Sig} {P : Program}
    (hc : ∀ f k s body, inst f k = some s → P.fn f = some body →
      ∃ g hs ls n, confirm (κ := κ) g inst s body hs = .ok (ls, n) ∧ Valid ls)
    (hp : ∀ f k s, inst f k = some s → P.fn f = none → Conforms (P.prim f) s)
    {f : Nat} {k : κ} {s : Sig} {c : Cmd} (hf : P.fn f = some c) (hs : inst f k = some s)
    {ρ : Valn} {vs : List Value} (hvs : All2 (fun v τ => Ty.has ρ τ v) vs s.params)
    (hreq : ∀ φ ∈ s.requires, φ.holds ρ) {r : Cfg} (hr : Steps P (.run c (bind vs) .nil) r) :
    r ≠ .err ∧ (r.final ∨ ∃ r', Step P r r') ∧
    ∀ v, r = .fin v → ∃ ρ', Agree s.n ρ ρ' ∧ (∀ φ ∈ s.ensures, φ.holds ρ') ∧ s.ret.has ρ' v := by
  have hP : ProgramOk semantic (fun f s => ∃ k, inst f k = some s) P := by
    rintro f s ⟨k, hk⟩
    split
    · rename_i body hb
      obtain ⟨g, hs, ls, n, h, hv⟩ := hc f k s body hk hb
      exact confirm_sound h hv
    · rename_i hb
      exact hp f k s hk hb
  exact soundness hP ⟨k, hs⟩ hf hvs hreq hr

end ShapeCalculus
