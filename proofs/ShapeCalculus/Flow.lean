import ShapeCalculus.Soundness

/-!
# A checker for hinted programs

`flow` walks a command from a symbolic state, as the type system does, and
collects what it needs of the solver as a list of obligations. Everything that
has to be guessed (which overload, how a loop's locals change, substitutions)
comes from outside: from the hints, or from finders about which nothing is
proved. `flow_sound` says that if the obligations are valid then the command is
`Typed`, whatever was guessed.
-/

namespace ShapeCalculus

deriving instance DecidableEq, Ord for Op, Dim, Item, Fact, Ty
deriving instance Repr for Op, Dim, Item, Fact, Ty

/-! ## Obligations -/

/-- Something for the solver: the goal has to hold wherever the hyps do. -/
structure Obl where
  hyps : List Fact
  goal : Fact

def Obl.valid (o : Obl) : Prop := semantic.proves o.hyps o.goal

def Valid (os : List Obl) : Prop := ∀ o ∈ os, o.valid

theorem Valid.left {a b} (h : Valid (a ++ b)) : Valid a :=
  fun o ho => h o (List.mem_append_left _ ho)
theorem Valid.right {a b} (h : Valid (a ++ b)) : Valid b :=
  fun o ho => h o (List.mem_append_right _ ho)
theorem Valid.append {a b} (h : Valid a) (h' : Valid b) : Valid (a ++ b) :=
  fun o ho => (List.mem_append.1 ho).elim (h o) (h' o)

def ask (Φ : List Fact) (φ : Fact) : List Obl := if φ ∈ Φ then [] else [⟨Φ, φ⟩]

theorem ask_sound {Φ φ} (h : Valid (ask Φ φ)) : semantic.proves Φ φ := by
  unfold ask at h
  split at h
  · rename_i hm; exact fun ρ hρ => hρ φ hm
  · exact h _ (List.mem_singleton.2 rfl)

def askEq (Φ : List Fact) (a b : Dim) : List Obl := if a = b then [] else ask Φ (.eq a b)

theorem askEq_sound {Φ a b} (h : Valid (askEq Φ a b)) : semantic.proves Φ (.eq a b) := by
  unfold askEq at h
  split at h
  · rename_i hm; subst hm; exact fun ρ _ => rfl
  · exact ask_sound h

/-- Two shapes are the same if they are item by item. A list variable is only
known to equal itself. -/
def askSeq (Φ : List Fact) : Shape → Shape → Option (List Obl)
  | [], [] => some []
  | .dim a :: s, .dim b :: t => (askSeq Φ s t).map (askEq Φ a b ++ ·)
  | .lst A :: s, .lst B :: t => if A = B then askSeq Φ s t else none
  | _, _ => none

theorem askSeq_sound {Φ} : ∀ {s t os}, askSeq Φ s t = some os → Valid os →
    semantic.proves Φ (.seq s t)
  | [], [], _, _, _ => fun ρ _ => rfl
  | .dim a :: s, .dim b :: t, os, h, hv => by
    simp only [askSeq, Option.map_eq_some_iff] at h
    obtain ⟨os', h', rfl⟩ := h
    intro ρ hρ
    have h₁ := askEq_sound hv.left ρ hρ
    have h₂ := askSeq_sound h' hv.right ρ hρ
    simp only [Fact.holds] at h₁ h₂ ⊢
    simp [evS, Item.ev, h₁, h₂]
  | .lst A :: s, .lst B :: t, os, h, hv => by
    simp only [askSeq] at h
    split at h
    · rename_i hAB; subst hAB
      intro ρ hρ
      have h₂ := askSeq_sound h hv ρ hρ
      simp only [Fact.holds] at h₂ ⊢
      simp [evS, h₂]
    · exact absurd h (by simp)
  | [], .dim _ :: _, _, h, _ | [], .lst _ :: _, _, h, _ | .dim _ :: _, [], _, h, _
  | .lst _ :: _, [], _, h, _ | .dim _ :: _, .lst _ :: _, _, h, _
  | .lst _ :: _, .dim _ :: _, _, h, _ => by simp [askSeq] at h

def both? (a b : Option (List Obl)) : Option (List Obl) :=
  match a, b with
  | some a, some b => some (a ++ b)
  | _, _ => none

theorem both?_some {a b os} (h : both? a b = some os) :
    ∃ x y, a = some x ∧ b = some y ∧ os = x ++ y := by
  unfold both? at h
  split at h
  · simp only [Option.some.injEq] at h; exact ⟨_, _, rfl, rfl, h.symm⟩
  · exact absurd h (by simp)

def askLe (Φ : List Fact) : Ty → Ty → Option (List Obl)
  | .arr s, .arr t => askSeq Φ s t
  | .shp s, .shp t => askSeq Φ s t
  | .int a, .int b => some (askEq Φ a b)
  | .int _, .intU => some []
  | .intU, .intU => some []
  | .unit, .unit => some []
  | .pair a b, .pair a' b' => both? (askLe Φ a a') (askLe Φ b b')
  | .list a s, .list b t =>
    match askSeq Φ s t with
    | some os => some (askEq Φ a b ++ os)
    | none => some (askEq Φ a (.lit 0) ++ askEq Φ b (.lit 0))
  | .opt a, .opt b => askLe Φ a b
  | .unit, .opt _ => some []
  | a, .opt b => askLe Φ a b
  | _, _ => none

theorem askLe_sound {Φ} {τ τ' os} (h : askLe Φ τ τ' = some os) (hv : Valid os) :
    Le semantic Φ τ τ' := by
  induction τ, τ' using askLe.induct (Φ := Φ) generalizing os <;> try simp only [askLe] at h
  case case1 => exact .arr (askSeq_sound h hv)
  case case2 => exact .shp (askSeq_sound h hv)
  case case3 => cases h; exact .int (askEq_sound hv)
  case case4 => exact .intU
  case case5 => exact .intUU
  case case6 => exact .unit
  case case7 iha ihb =>
    obtain ⟨x, y, hx, hy, rfl⟩ := both?_some h
    exact .pair (iha hx hv.left) (ihb hy hv.right)
  case case8 hs =>
    simp_all only [Option.some.injEq]; subst h
    exact .list (askEq_sound hv.left) (askSeq_sound hs hv.right)
  case case9 hs =>
    simp_all only [Option.some.injEq]; subst h
    exact .nil (askEq_sound hv.left) (askEq_sound hv.right)
  case case10 ih => exact .opt (ih h hv)
  case case11 => exact .none
  case case12 ih => exact .some (ih h hv)
  case case13 => simp at h

/-! ## Scoping, as a test -/

instance Dim.decScoped (n : Nat) : (e : Dim) → Decidable (e.scoped n)
  | .var x => inferInstanceAs (Decidable (x < n))
  | .lit _ => inferInstanceAs (Decidable True)
  | .bin _ a b => @instDecidableAnd _ _ (Dim.decScoped n a) (Dim.decScoped n b)
  | .prod A => inferInstanceAs (Decidable (A < n))
  | .rank A => inferInstanceAs (Decidable (A < n))

instance decScopedS (n : Nat) : (s : Shape) → Decidable (scopedS n s)
  | [] => inferInstanceAs (Decidable True)
  | .dim e :: s => @instDecidableAnd _ _ (Dim.decScoped n e) (decScopedS n s)
  | .lst A :: s => @instDecidableAnd _ _ (inferInstanceAs (Decidable (A < n))) (decScopedS n s)

instance Fact.decScoped (n : Nat) : (p : Fact) → Decidable (p.scoped n)
  | .ff => inferInstanceAs (Decidable True)
  | .le a b | .lt a b | .eq a b =>
    @instDecidableAnd _ _ (Dim.decScoped n a) (Dim.decScoped n b)
  | .seq s t => @instDecidableAnd _ _ (decScopedS n s) (decScopedS n t)
  | .nneg s => decScopedS n s
  | .not p => Fact.decScoped n p
  | .and p q | .or p q | .imp p q =>
    @instDecidableAnd _ _ (Fact.decScoped n p) (Fact.decScoped n q)

instance Ty.decScoped (n : Nat) : (τ : Ty) → Decidable (τ.scoped n)
  | .arr s | .shp s => decScopedS n s
  | .int e => Dim.decScoped n e
  | .intU | .unit => inferInstanceAs (Decidable True)
  | .pair a b => @instDecidableAnd _ _ (Ty.decScoped n a) (Ty.decScoped n b)
  | .opt a => Ty.decScoped n a
  | .list e s => @instDecidableAnd _ _ (Dim.decScoped n e) (decScopedS n s)

/-! ## States that can be listed -/

structure CS where
  n : Nat
  facts : List Fact
  env : List (Nat × Ty)

def look (env : List (Nat × Ty)) (x : Nat) : Option Ty :=
  match env with
  | [] => none
  | (y, τ) :: l => if x = y then some τ else look l x

theorem look_mem {env x τ} (h : look env x = some τ) : (x, τ) ∈ env := by
  induction env with
  | nil => simp [look] at h
  | cons p l ih =>
    obtain ⟨y, τ'⟩ := p
    simp only [look] at h
    split at h
    · rename_i hy; subst hy; cases h; exact List.mem_cons_self ..
    · exact List.mem_cons_of_mem _ (ih h)

def CS.st (c : CS) : State := ⟨c.n, c.facts, look c.env⟩

def CS.assume (c : CS) (φ : Fact) : CS := { c with facts := φ :: c.facts }

def CS.set (c : CS) (x : Nat) (τ : Ty) : CS :=
  { c with env := (x, τ) :: c.env.filter (fun p => p.1 != x) }

theorem CS.assume_st (c : CS) (φ) : (c.assume φ).st = c.st.assume φ := rfl

theorem look_filter {env : List (Nat × Ty)} {x y : Nat} (h : y ≠ x) :
    look (env.filter (fun p => p.1 != x)) y = look env y := by
  induction env with
  | nil => rfl
  | cons p l ih =>
    obtain ⟨z, τ⟩ := p
    simp only [List.filter_cons]
    split
    · simp only [look, ih]
    · rename_i hz
      have : z = x := by simpa using hz
      subst this
      simp only [look, ite_eq_right h, ih]

theorem CS.set_env (c : CS) (x τ) : look (c.set x τ).env = upd (look c.env) x τ := by
  funext y
  simp only [CS.set, look, upd]
  split
  · rfl
  · rename_i h; exact look_filter h

theorem CS.set_st (c : CS) (x τ) : (c.set x τ).st = c.st.set x τ := by
  simp only [CS.st, State.set, CS.set_env]; rfl

/-- Every fact and type of c is in scope. -/
def CS.wf (c : CS) : Bool :=
  c.facts.all (fun φ => decide (φ.scoped c.n)) && c.env.all (fun p => decide (p.2.scoped c.n))

theorem CS.wf_sound {c : CS} (h : c.wf = true) : c.st.wf := by
  simp only [CS.wf, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at h
  exact ⟨h.1, fun x τ hx => h.2 _ (look_mem hx)⟩

/-! ## Going to a state -/

/-- θ, but the variables below b stay. -/
def Subst.pin (θ : Subst) (b : Nat) : Subst :=
  ⟨fun x => if x < b then .var x else θ.d x, fun A => if A < b then [.lst A] else θ.l A⟩

def askAll (Φ : List Fact) : List Fact → List Obl
  | [] => []
  | φ :: l => ask Φ φ ++ askAll Φ l

theorem askAll_sound {Φ l} (h : Valid (askAll Φ l)) : ∀ φ ∈ l, semantic.proves Φ φ := by
  induction l with
  | nil => simp
  | cons φ l ih =>
    intro ψ hψ
    rcases List.mem_cons.1 hψ with rfl | hψ
    · exact ask_sound h.left
    · exact ih h.right ψ hψ

/-- env's types are some of those in the locals of c, at θ. -/
def askEnv (c : CS) (θ : Subst) : List (Nat × Ty) → Option (List Obl)
  | [] => some []
  | (x, τ) :: l =>
    match look c.env x with
    | some τ' => both? (askLe c.facts τ' (τ.sub θ)) (askEnv c θ l)
    | none => none

theorem askEnv_sound {c : CS} {θ env os} (h : askEnv c θ env = some os) (hv : Valid os) :
    ∀ p ∈ env, ∃ τ', look c.env p.1 = some τ' ∧ Le semantic c.facts τ' (p.2.sub θ) := by
  induction env generalizing os with
  | nil => simp
  | cons p l ih =>
    obtain ⟨x, τ⟩ := p
    simp only [askEnv] at h
    split at h
    · rename_i τ' hx
      obtain ⟨a, b, ha, hb, rfl⟩ := both?_some h
      intro q hq
      rcases List.mem_cons.1 hq with rfl | hq
      · exact ⟨τ', hx, askLe_sound ha hv.left⟩
      · exact ih hb hv.right q hq
    · exact absurd h (by simp)

/-- What it takes for c to be one of the states that X describes, whose variables
from b on are given by θ. -/
def askGoes (c : CS) (b : Nat) (X : CS) (θ : Subst) : Option (List Obl) :=
  (askEnv c (θ.pin b) X.env).map (askAll c.facts (X.facts.map (·.sub (θ.pin b))) ++ ·)

theorem askGoes_sound {c b X θ os} (h : askGoes c b X θ = some os) (hv : Valid os) :
    Goes semantic c.st ⟨b, X.st⟩ := by
  simp only [askGoes, Option.map_eq_some_iff] at h
  obtain ⟨os', h', rfl⟩ := h
  refine ⟨θ.pin b, fun x hx => by have hx : x < b := hx; simp [Subst.pin, hx], fun φ hφ => ?_, fun x τ hx => ?_⟩
  · exact askAll_sound hv.left _ (List.mem_map_of_mem hφ)
  · exact askEnv_sound h' hv.right _ (look_mem hx)

theorem Subst.id_comp (ρ : Valn) : ρ.comp Subst.id = ρ := by
  simp [Valn.comp, Subst.id, Dim.ev, evS, Item.ev]

theorem Le.of_same {Φ} {σ σ' : Subst}
    (h : ∀ ρ : Valn, (∀ ψ ∈ Φ, ψ.holds ρ) → (ρ.comp σ').comp σ = ρ) (τ : Ty) :
    Le semantic Φ τ ((τ.sub σ).sub σ') := by
  have hs : ∀ s, semantic.proves Φ (.seq s (subS σ' (subS σ s))) := by
    intro s ρ hρ; simp only [Fact.holds, subS_ev, h ρ hρ]
  have he : ∀ e, semantic.proves Φ (.eq e ((e.sub σ).sub σ')) := by
    intro e ρ hρ; simp only [Fact.holds, Dim.sub_ev, h ρ hρ]
  induction τ with
  | arr s => exact .arr (hs s)
  | shp s => exact .shp (hs s)
  | int e => exact .int (he e)
  | intU => exact .intUU
  | unit => exact .unit
  | pair a b iha ihb => exact .pair iha ihb
  | opt a ih => exact .opt ih
  | list e s => exact .list (he e) (hs s)

theorem Le.id {Φ} (τ : Ty) : Le semantic Φ τ (τ.sub Subst.id) := by
  have hs : ∀ s, semantic.proves Φ (.seq s (subS Subst.id s)) := by
    intro s ρ _; simp only [Fact.holds, subS_ev, Subst.id_comp]
  have he : ∀ e, semantic.proves Φ (.eq e (e.sub Subst.id)) := by
    intro e ρ _; simp only [Fact.holds, Dim.sub_ev, Subst.id_comp]
  induction τ with
  | arr s => exact .arr (hs s)
  | shp s => exact .shp (hs s)
  | int e => exact .int (he e)
  | intU => exact .intUU
  | unit => exact .unit
  | pair a b iha ihb => exact .pair iha ihb
  | opt a ih => exact .opt ih
  | list e s => exact .list (he e) (hs s)

/-- A state goes to itself. -/
theorem Goes.refl (S : State) (b : Nat) : Goes semantic S ⟨b, S⟩ := by
  refine ⟨Subst.id, fun x _ => ⟨rfl, rfl⟩, fun φ hφ ρ hρ => ?_, fun x τ hx => ⟨τ, hx, Le.id τ⟩⟩
  rw [Fact.sub_holds, Subst.id_comp]; exact hρ φ hφ

/-! ## What holds of any value -/

def knownOf : Ty → List Fact
  | .arr s => [.nneg s]
  | .list e _ => [.le (.lit 0) e]
  | .pair a b => knownOf a ++ knownOf b
  | _ => []

theorem knownOf_sound {τ φ} (h : φ ∈ knownOf τ) : Known τ φ := by
  induction τ with
  | arr s => simp only [knownOf, List.mem_singleton] at h; subst h; exact .arr
  | list e s => simp only [knownOf, List.mem_singleton] at h; subst h; exact .len
  | pair a b iha ihb =>
    simp only [knownOf, List.mem_append] at h
    exact h.elim (fun h => .fst (iha h)) (fun h => .snd (ihb h))
  | _ => simp [knownOf] at h

/-- The state with what's known of its locals added to the facts. -/
def CS.learn (c : CS) : CS :=
  { c with facts :=
      ((c.env.flatMap fun p => knownOf p.2).filter (fun φ => !c.facts.contains φ)).eraseDups
        ++ c.facts }

theorem learn_aux {G n env cmd Q} : ∀ (l facts : List Fact),
    (∀ φ ∈ l, ∃ x τ, look env x = some τ ∧ Known τ φ) →
    Typed semantic G ⟨n, l ++ facts, look env⟩ cmd Q →
    Typed semantic G ⟨n, facts, look env⟩ cmd Q
  | [], _, _, h => h
  | φ :: l, facts, hl, h => by
    obtain ⟨x, τ, hx, hk⟩ := hl φ (List.mem_cons_self ..)
    refine learn_aux l facts (fun ψ hψ => hl ψ (List.mem_cons_of_mem _ hψ)) ?_
    exact .known (S := ⟨n, l ++ facts, look env⟩) hx hk h

/-- Each entry of env is the one that's found. -/
def CS.distinct (c : CS) : Bool := c.env.all fun p => look c.env p.1 == some p.2

theorem learn_sound {G cmd Q} {c : CS} (hd : c.distinct = true)
    (h : Typed semantic G c.learn.st cmd Q) : Typed semantic G c.st cmd Q := by
  refine learn_aux _ c.facts (fun φ hφ => ?_) h
  rw [List.mem_eraseDups] at hφ
  obtain ⟨p, hp, hk⟩ := List.mem_flatMap.1 (List.mem_filter.1 hφ).1
  simp only [CS.distinct, List.all_eq_true, beq_iff_eq] at hd
  exact ⟨p.1, p.2, hd p hp, knownOf_sound hk⟩

/-! ## Splitting a list variable -/

/-- Puts s for the list variable A. -/
def Subst.lst (A : Nat) (s : Shape) : Subst :=
  ⟨.var, fun B => if B = A then s else [.lst B]⟩

/-- A list variable's parts, once it's known to have a dim. -/
def parts (n : Nat) (right : Bool) : Shape :=
  if right then [.lst n, .dim (.var n)] else [.dim (.var n), .lst n]

def CS.unfold (c : CS) (A : Nat) (right : Bool) : CS :=
  let σ := Subst.lst A (parts c.n right)
  ⟨c.n + 1, c.facts.map (·.sub σ), c.env.map fun p => (p.1, p.2.sub σ)⟩

theorem look_map {f : Ty → Ty} (env x) :
    look (env.map fun p => (p.1, f p.2)) x = (look env x).map f := by
  induction env with
  | nil => rfl
  | cons p l ih =>
    obtain ⟨y, τ⟩ := p
    simp only [List.map_cons, look]
    split <;> simp_all

theorem unfold_sound {G cmd Q} {c : CS} {A : Nat} {right : Bool} (hw : c.wf = true) (hA : A < c.n)
    (hQ : Q.within c.n)
    (hr : semantic.proves c.facts (.le (.lit 1) (rankE [.lst A])))
    (h : Typed semantic G (c.unfold A right).st cmd Q) : Typed semantic G c.st cmd Q := by
  have key : ∀ (S' : State),
      S' = ⟨c.n + 1, .seq [.lst A] (parts c.n right) :: c.facts, look c.env⟩ →
      Typed semantic G S' cmd Q := by
    rintro S' rfl
    refine .weaken (b := c.n + 1) ?_ ?_ h
    · exact ⟨by have := hQ.1; omega, by have := hQ.2.1; omega, by have := hQ.2.2.1; omega,
        by have := hQ.2.2.2; omega⟩
    · have hsame : ∀ ρ : Valn, (∀ ψ ∈ Fact.seq [.lst A] (parts c.n right) :: c.facts, ψ.holds ρ) →
          ρ.comp (Subst.lst A (parts c.n right)) = ρ := by
        intro ρ hρ
        have h₁ := hρ _ (List.mem_cons_self ..)
        simp only [Fact.holds, evS, Item.ev, List.append_nil] at h₁
        refine Valn.ext rfl ?_
        funext B
        simp only [Valn.comp, Subst.lst]
        split
        · rename_i hB; subst hB; exact h₁.symm
        · simp [evS, Item.ev]
      refine ⟨Subst.id, fun x _ => ⟨rfl, rfl⟩, fun φ hφ ρ hρ => ?_, fun x τ hx => ?_⟩
      · obtain ⟨ψ, hψ, rfl⟩ := List.mem_map.1 hφ
        rw [Fact.sub_holds, Subst.id_comp, Fact.sub_holds, hsame ρ hρ]
        exact hρ ψ (List.mem_cons_of_mem _ hψ)
      · have hx : look (c.env.map fun p => (p.1, p.2.sub (Subst.lst A (parts c.n right)))) x = some τ := hx
        rw [look_map] at hx
        obtain ⟨τ', hx', rfl⟩ := Option.map_eq_some_iff.1 hx
        exact ⟨τ', hx', Le.of_same (fun ρ hρ => by rw [Subst.id_comp, hsame ρ hρ]) τ'⟩
  have hw' := CS.wf_sound hw
  cases right with
  | true => exact .unfoldR hw' (s := [.lst A]) ⟨hA, trivial⟩ hQ hr (key _ rfl)
  | false => exact .unfoldL hw' (s := [.lst A]) ⟨hA, trivial⟩ hQ hr (key _ rfl)

/-! ## The walk -/

/-- What a dim grows by in each iteration of a loop: a number, or the k-th dim or
int of a local, as it was before the loop. -/
inductive Amount
  | lit (k : Int)
  | at (x k : Nat)
deriving Repr

/-- How a loop's local changes in an iteration. -/
inductive Change
  | keep
  | int (a : Amount)
  /-- an array's dims, or a list's length and then its arrays' dims -/
  | dims (l : List Amount)
  | tup (l : List Change)
deriving Repr

inductive Hint
  /-- which overload a call takes -/
  | over (k : Nat)
  /-- whether what follows an if is checked after each branch; and the branches' hints -/
  | ite (split : Bool) (a b : List Hint)
  /-- whether the first iteration is checked by itself, with the hints a; how each
  carried local changes in it, and in the others, or none if only its type is known;
  and the hints for the other iterations -/
  | loop (peeled : Bool) (carried : List (Nat × Option (Change × Change))) (a b : List Hint)
  /-- this code can't run -/
  | dead
deriving Repr

/-- How a call is typed: by a signature of the callee, picked by κ, at σ. Or first a
list variable has to be split. -/
inductive Found (κ : Type)
  | use (k : κ) (σ : Subst)
  | unfold (A : Nat) (right : Bool)

structure LoopHint where
  peeled : Bool
  carried : List (Nat × Option (Change × Change))
  a : List Hint
  b : List Hint
  rest : List Hint

def loopHint : List Hint → LoopHint
  | .loop p l a b :: hs => ⟨p, l, a, b, hs⟩
  | hs => ⟨false, [], [], [], hs⟩

/-- What the walk has to guess. Nothing is assumed of these. -/
structure Guess (κ : Type) where
  call : Nat → CS → List Ty → List Hint → Except String (Found κ × List Hint)
  /-- a state that covers several, and how each is an instance of it -/
  join : Nat → List CS → Except String (CS × List Subst)
  /-- the invariant of a loop over x, whose variable n is the iteration -/
  inv : CS → Nat → Dim → LoopHint → Cmd → Except String CS
  /-- how a state is an instance of another, whose own variables start at b -/
  solve : Nat → CS → CS → Subst

/-- The states where a command may end. -/
structure Out where
  obls : List Obl
  norm : List CS
  brk : List CS
  cont : List CS

def need {α : Type} (o : Option α) (m : String) : Except String α :=
  match o with
  | some a => .ok a
  | none => .error m

def check (b : Bool) (m : String) : Except String Unit := if b then .ok () else .error m

def goesAll (b : Nat) (X : CS) : List (CS × Subst) → Except String (List Obl)
  | [] => .ok []
  | (c, θ) :: l => do
    let os ← need (askGoes c b X θ) "the locals don't have the types that they should"
    let rest ← goesAll b X l
    return os ++ rest

/-- One state for what follows: the only one, or one that covers them all. -/
def one {κ : Type} (g : Guess κ) (b : Nat) (cs : List CS) : Except String (CS × List Obl) :=
  match cs with
  | [] => .ok (⟨b, [.ff], []⟩, [])
  | [c] => .ok (c, [])
  | cs => do
    let (X, θs) ← g.join b cs
    check (θs.length == cs.length) "join"
    let os ← goesAll b X (cs.zip θs)
    return (X, os)

def argTys (c : CS) : List Nat → Option (List Ty)
  | [] => some []
  | y :: ys =>
    match look c.env y, argTys c ys with
    | some τ, some τs => some (τ :: τs)
    | _, _ => none

def askArgs (Φ : List Fact) (σ : Subst) : List Ty → List Ty → Option (List Obl)
  | [], [] => some []
  | τ :: τs, p :: ps => both? (askLe Φ τ (p.sub σ)) (askArgs Φ σ τs ps)
  | _, _ => none

def Subst.scopedB (σ : Subst) (m n : Nat) : Bool :=
  (List.range m).all fun x => decide ((σ.d x).scoped n) && decide (scopedS n (σ.l x))

def CS.after (c : CS) (x : Nat) (s : Sig) (σ : Subst) : CS :=
  let σ' := σ.fresh s.n c.n
  { (c.set x (s.ret.sub σ')) with
    n := c.n + s.ex
    facts := s.ensures.map (·.sub σ') ++ c.facts }

structure Setup (κ : Type) where
  g : Guess κ
  /-- the signatures of each function -/
  inst : Nat → κ → Option Sig
  /-- what the function being checked returns: its variables, and local 0's type -/
  ret : CS
  retb : Nat

def Setup.sigs {κ : Type} (p : Setup κ) : Sigs := fun f s => ∃ k, p.inst f k = some s

def plus (i a : Dim) : Dim := .bin .add a i

variable {κ : Type}

/-- Splits list variables until the call can be typed. -/
def callStep (p : Setup κ) (x f : Nat) (ys : List Nat) :
    Nat → CS → List Hint → Except String (CS × List Obl × List Hint)
  | 0, _, _ => .error "too many list variables to split"
  | fuel + 1, c, hs => do
    let τs ← need (argTys c ys) "an argument has no type"
    let (r, hs') ← p.g.call f c τs hs
    match r with
    | .unfold A right =>
      check (c.wf && decide (A < c.n)) "scope"
      let (c', os, hs) ← callStep p x f ys fuel (c.unfold A right) hs
      return (c', ask c.facts (.le (.lit 1) (rankE [.lst A])) ++ os, hs)
    | .use k σ =>
      let s ← need (p.inst f k) "no such signature"
      check (c.wf && σ.scopedB s.n c.n) "scope"
      let os ← need (askArgs c.facts σ τs s.params) "the arguments don't have the parameters' types"
      return (c.after x s σ, os ++ askAll c.facts (s.requires.map (·.sub σ)), hs')

def flow (p : Setup κ) : Nat → CS → Cmd → List Hint → Except String (Out × List Hint)
  | 0, _, _, _ => .error "too deep"
  | fuel + 1, c, cmd, hs =>
    match hs with
    | .dead :: hs => .ok (⟨ask c.facts .ff, [], [], []⟩, hs)
    | hs =>
      match cmd with
      | .skip => .ok (⟨[], [c], [], []⟩, hs)
      | .brk => .ok (⟨[], [], [c], []⟩, hs)
      | .cont => .ok (⟨[], [], [], [c]⟩, hs)
      | .raise => .ok (⟨[], [], [], []⟩, hs)
      | .ret y => do
        let τ ← need (look c.env y) "what's returned has no type"
        let c' : CS := { c with env := [(0, τ)] }
        let os ← need (askGoes c' p.retb p.ret (p.g.solve p.retb c' p.ret))
          "the return value doesn't have the declared type"
        return (⟨os, [], [], []⟩, hs)
      | .set x r => do
        let τ ← need (r.ty (look c.env)) "an unknown local, or not a tuple"
        return (⟨[], [c.set x τ], [], []⟩, hs)
      | .assert b => do
        let φ ← need (b.fact (look c.env)) "a test of what isn't an int"
        return (⟨[], [c.assume φ], [], []⟩, hs)
      | .call x f ys => do
        let (c', os, hs) ← callStep p x f ys 9 c hs
        return (⟨os, [c'], [], []⟩, hs)
      | .ite b c₁ c₂ => do
        let φ ← need (b.fact (look c.env)) "a test of what isn't an int"
        match hs with
        | .ite _ h₁ h₂ :: hs =>
          let (o₁, _) ← flow p fuel (c.assume φ) c₁ h₁
          let (o₂, _) ← flow p fuel (c.assume (.not φ)) c₂ h₂
          return (⟨o₁.obls ++ o₂.obls, o₁.norm ++ o₂.norm, o₁.brk ++ o₂.brk,
            o₁.cont ++ o₂.cont⟩, hs)
        | hs =>
          let (o₁, hs) ← flow p fuel (c.assume φ) c₁ hs
          let (o₂, hs) ← flow p fuel (c.assume (.not φ)) c₂ hs
          return (⟨o₁.obls ++ o₂.obls, o₁.norm ++ o₂.norm, o₁.brk ++ o₂.brk,
            o₁.cont ++ o₂.cont⟩, hs)
      | .seq (.ite b c₁ c₂) rest =>
        match hs with
        | .ite true h₁ h₂ :: _ => do
          let φ ← need (b.fact (look c.env)) "a test of what isn't an int"
          let (o₁, _) ← flow p fuel (c.assume φ) (c₁.andThen rest) h₁
          let (o₂, _) ← flow p fuel (c.assume (.not φ)) (c₂.andThen rest) h₂
          return (⟨o₁.obls ++ o₂.obls, o₁.norm ++ o₂.norm, o₁.brk ++ o₂.brk, o₁.cont ++ o₂.cont⟩, [])
        | hs => flowSeq p fuel c (.ite b c₁ c₂) rest hs
      | .seq a rest => flowSeq p fuel c a rest hs
      | .loop x y z body => do
        let a ← need (match look c.env y with | some (.int a) => some a | _ => none) "a loop's bound isn't an int"
        let b ← need (match look c.env z with | some (.int b) => some b | _ => none) "a loop's bound isn't an int"
        let h := loopHint hs
        let I ← p.g.inv c x a h body
        check (c.wf && decide (c.n < I.n)) "scope"
        let i := Dim.var c.n
        let I₀ := I.assume (.eq i (.lit 0))
        let base ← need (askGoes c c.n I₀ (p.g.solve c.n c I₀))
          "the locals don't have the types they should before the loop"
        let S := ((I.assume (.le (.lit 0) i)).assume (.lt (plus i a) b)).set x (.int (plus i a))
        let I' : CS := ⟨I.n, I.facts.map (·.sub (.one c.n (plus (.lit 1) i))),
          I.env.map fun q => (q.1, q.2.sub (.one c.n (plus (.lit 1) i)))⟩
        let o ← flowBody p fuel S (.eq i (.lit 0)) body h
        let step ← goesAll (c.n + 1) I'
          ((o.norm ++ o.cont).map fun t => (t, p.g.solve (c.n + 1) t I'))
        let E := ((I.assume (.le (.lit 0) i)).assume (.le b (plus i a))).assume
          (.or (.eq i (.lit 0)) (.eq (plus i a) b))
        return (⟨base ++ (o.obls ++ step), o.brk ++ [E], [], []⟩, h.rest)
where
  flowBody (p : Setup κ) (fuel : Nat) (S : CS) (φ : Fact) (body : Cmd) (h : LoopHint) :
      Except String Out := do
    check S.distinct "scope"
    match h.peeled with
    | true =>
      let (o₁, _) ← flow p fuel (S.learn.assume φ) body h.a
      let (o₂, _) ← flow p fuel (S.learn.assume (.not φ)) body h.b
      return ⟨o₁.obls ++ o₂.obls, o₁.norm ++ o₂.norm, o₁.brk ++ o₂.brk, o₁.cont ++ o₂.cont⟩
    | false =>
      let (o, _) ← flow p fuel S.learn body h.b
      return o
  flowSeq (p : Setup κ) (fuel : Nat) (c : CS) (a rest : Cmd) (hs : List Hint) :
      Except String (Out × List Hint) := do
    let (o₁, hs) ← flow p fuel c a hs
    let (m, os) ← one p.g c.n o₁.norm
    check (decide (c.n ≤ m.n) && m.distinct) "scope"
    if o₁.norm.isEmpty then
      return (⟨o₁.obls, [], o₁.brk, o₁.cont⟩, hs)
    let (o₂, hs) ← flow p fuel m.learn rest hs
    return (⟨o₁.obls ++ (os ++ o₂.obls), o₂.norm, o₁.brk ++ o₂.brk, o₁.cont ++ o₂.cont⟩, hs)

/-! ## Its soundness -/

theorem bind_ok {α β ε : Type} {x : Except ε α} {f : α → Except ε β} {b : β} :
    (x >>= f) = .ok b ↔ ∃ a, x = .ok a ∧ f a = .ok b := by
  cases x <;> simp [Bind.bind, Except.bind]

theorem need_ok {α : Type} {o : Option α} {m a} : need o m = .ok a ↔ o = some a := by
  cases o <;> simp [need]

theorem check_ok {b m u} : check b m = .ok u ↔ b = true := by
  cases b <;> simp [check]

theorem pure_ok {α ε : Type} {a b : α} : (pure a : Except ε α) = .ok b ↔ a = b := by
  simp [pure, Except.pure]

theorem goesAll_sound {b X} : ∀ {l os}, goesAll b X l = .ok os → Valid os →
    ∀ q ∈ l, Goes semantic q.1.st ⟨b, X.st⟩
  | [], _, _, _ => by simp
  | (c, θ) :: l, os, h, hv => by
    simp only [goesAll, bind_ok, need_ok, pure_ok] at h
    obtain ⟨os₁, h₁, os₂, h₂, rfl⟩ := h
    intro q hq
    rcases List.mem_cons.1 hq with rfl | hq
    · exact askGoes_sound h₁ hv.left
    · exact goesAll_sound h₂ hv.right q hq

theorem one_sound {g : Guess κ} {b cs m os} (h : one g b cs = .ok (m, os)) (hv : Valid os) :
    ∀ c ∈ cs, Goes semantic c.st ⟨b, m.st⟩ := by
  unfold one at h
  split at h
  · simp
  · simp only [Except.ok.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    intro c hc; rw [List.mem_singleton.1 hc]; exact Goes.refl _ _
  · simp only [bind_ok, check_ok, pure_ok] at h
    obtain ⟨⟨X, θs⟩, _, _, hl, os', h', heq⟩ := h
    simp only [Prod.mk.injEq] at heq
    obtain ⟨rfl, rfl⟩ := heq
    intro c hc
    obtain ⟨i, hi, rfl⟩ := List.getElem_of_mem hc
    have hl : θs.length = cs.length := by simpa using hl
    have hm : (cs[i], θs[i]'(by omega)) ∈ cs.zip θs := by
      rw [List.mem_iff_getElem]
      exact ⟨i, by simp; omega, by simp⟩
    exact goesAll_sound h' hv _ hm

theorem argTys_sound {c : CS} {σ : Subst} : ∀ {ys τs ps os}, argTys c ys = some τs →
    askArgs c.facts σ τs ps = some os → Valid os →
    All2 (fun y q => ∃ τ, c.st.env y = some τ ∧ Le semantic c.st.facts τ (q.sub σ)) ys ps
  | [], τs, ps, os, h, h', _ => by
    simp only [argTys, Option.some.injEq] at h; subst h
    cases ps with
    | nil => exact .nil
    | cons => simp [askArgs] at h'
  | y :: ys, τs, ps, os, h, h', hv => by
    simp only [argTys] at h
    split at h
    · rename_i τ τs' hy hys
      simp only [Option.some.injEq] at h; subst h
      cases ps with
      | nil => simp [askArgs] at h'
      | cons q ps =>
        simp only [askArgs] at h'
        obtain ⟨a, b, ha, hb, rfl⟩ := both?_some h'
        exact .cons ⟨τ, hy, askLe_sound ha hv.left⟩ (argTys_sound hys hb hv.right)
    · exact absurd h (by simp)

theorem scopedB_sound {σ : Subst} {m n} (h : σ.scopedB m n = true) : σ.scoped m n := by
  intro x hx
  simp only [Subst.scopedB, List.all_eq_true, Bool.and_eq_true, decide_eq_true_eq] at h
  exact h x (List.mem_range.2 hx)

theorem CS.after_st (c : CS) (x s σ) : (c.after x s σ).st = c.st.after x s σ := by
  simp only [CS.st, CS.after, State.after, CS.set_env]

theorem Post.within.mono {Q : Post} {m n} (h : Q.within m) (hm : m ≤ n) : Q.within n :=
  ⟨Nat.le_trans h.1 hm, Nat.le_trans h.2.1 hm, Nat.le_trans h.2.2.1 hm,
    Nat.le_trans h.2.2.2 hm⟩

theorem callStep_sound {p : Setup κ} {x f ys Q} : ∀ {fuel c hs c' os hs'},
    callStep p x f ys fuel c hs = .ok (c', os, hs') → Q.within c.n → Valid os →
    Goes semantic c'.st Q.norm → Typed semantic p.sigs c.st (.call x f ys) Q
  | 0, _, _, _, _, _, h, _, _, _ => by simp [callStep] at h
  | fuel + 1, c, hs, c', os, hs', h, hQ, hv, hg => by
    simp only [callStep, bind_ok, need_ok] at h
    obtain ⟨τs, hτ, ⟨r, hs₁⟩, _, h⟩ := h
    cases r with
    | unfold A right =>
      simp only [bind_ok, check_ok, pure_ok, Bool.and_eq_true, decide_eq_true_eq,
        Prod.mk.injEq] at h
      obtain ⟨_, ⟨hw, hA⟩, ⟨c₁, os₁, hs₂⟩, h', rfl, rfl, rfl⟩ := h
      exact unfold_sound hw hA hQ (ask_sound hv.left)
        (callStep_sound h' (hQ.mono (Nat.le_succ _)) hv.right hg)
    | use k σ =>
      simp only [bind_ok, check_ok, need_ok, pure_ok, Bool.and_eq_true, Prod.mk.injEq] at h
      obtain ⟨s, hs, _, ⟨hw, hσ⟩, os₁, ho, rfl, rfl, rfl⟩ := h
      refine .call ⟨k, hs⟩ (CS.wf_sound hw) (scopedB_sound hσ) hQ.1
        (argTys_sound hτ ho hv.left) (fun φ hφ => ?_) (CS.after_st .. ▸ hg)
      exact askAll_sound hv.right _ (List.mem_map_of_mem hφ)

/-- What flow's result means: the command is typed for any post that its ends go to. -/
def Good (p : Setup κ) (c : CS) (cmd : Cmd) (o : Out) : Prop :=
  ∀ Q : Post, Q.within c.n → Q.ret = ⟨p.retb, p.ret.st⟩ → Valid o.obls →
    (∀ t ∈ o.norm, Goes semantic t.st Q.norm) →
    (∀ t ∈ o.brk, Goes semantic t.st Q.brk) →
    (∀ t ∈ o.cont, Goes semantic t.st Q.cont) →
    Typed semantic p.sigs c.st cmd Q

theorem cases_ite {p : Setup κ} {c : CS} {b φ c₁ c₂ o₁ o₂}
    (hφ : b.fact (look c.env) = some φ)
    (h₁ : Good p (c.assume φ) c₁ o₁) (h₂ : Good p (c.assume (.not φ)) c₂ o₂) :
    Good p c (.ite b c₁ c₂) ⟨o₁.obls ++ o₂.obls, o₁.norm ++ o₂.norm, o₁.brk ++ o₂.brk,
      o₁.cont ++ o₂.cont⟩ := by
  intro Q hQ hr hv hn hb hc
  exact .ite hφ
    (h₁ Q hQ hr hv.left (fun t ht => hn t (List.mem_append_left _ ht))
      (fun t ht => hb t (List.mem_append_left _ ht)) fun t ht => hc t (List.mem_append_left _ ht))
    (h₂ Q hQ hr hv.right (fun t ht => hn t (List.mem_append_right _ ht))
      (fun t ht => hb t (List.mem_append_right _ ht)) fun t ht => hc t (List.mem_append_right _ ht))

theorem flowSeq_good {p : Setup κ} {fuel}
    (ih : ∀ {c cmd hs o hs'}, flow p fuel c cmd hs = .ok (o, hs') → Good p c cmd o)
    {c a rest hs o hs'} (h : flow.flowSeq p fuel c a rest hs = .ok (o, hs')) :
    Good p c (.seq a rest) o := by
  simp only [flow.flowSeq, bind_ok, check_ok, Bool.and_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨o₁, hs₁⟩, h₁, ⟨m, os⟩, hm, _, ⟨hn, hd⟩, h⟩ := h
  intro Q hQ hr hv hnorm hbrk hcont
  split at h
  · rename_i he
    simp only [pure_ok, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    have he : o₁.norm = [] := by simpa using he
    refine .seq (M := (⟨c.n, [.ff], []⟩ : CS).st) hQ
      (ih h₁ { Q with norm := ⟨c.n, _⟩ } ⟨Nat.le_refl _, hQ.2⟩ hr hv (by simp [he]) hbrk hcont) ?_
    exact .absurd fun ρ h => h .ff (List.mem_cons_self ..)
  · simp only [bind_ok, pure_ok, Prod.mk.injEq] at h
    obtain ⟨⟨o₂, hs₂⟩, h₂, rfl, rfl⟩ := h
    refine .seq (M := m.st) hQ
      (ih h₁ { Q with norm := ⟨c.n, _⟩ } ⟨Nat.le_refl _, hQ.2⟩ hr hv.left
        (one_sound hm hv.right.left)
        (fun t ht => hbrk t (List.mem_append_left _ ht))
        fun t ht => hcont t (List.mem_append_left _ ht)) ?_
    exact learn_sound hd (ih h₂ Q (hQ.mono hn) hr hv.right.right hnorm
      (fun t ht => hbrk t (List.mem_append_right _ ht))
      fun t ht => hcont t (List.mem_append_right _ ht))

theorem CS.map_st (c : CS) (σ : Subst) :
    (⟨c.n, c.facts.map (·.sub σ), c.env.map fun q => (q.1, q.2.sub σ)⟩ : CS).st = c.st.sub σ := by
  simp only [CS.st, State.sub]
  congr 1
  funext x; exact look_map _ _

theorem loop_body {p : Setup κ} {fuel}
    (ih : ∀ {c cmd hs o hs'}, flow p fuel c cmd hs = .ok (o, hs') → Good p c cmd o)
    {S : CS} {φ body hint o} (h : flow.flowBody p fuel S φ body hint = .ok o) :
    Good p S body o := by
  simp only [flow.flowBody, bind_ok, check_ok] at h
  obtain ⟨_, hd, h⟩ := h
  suffices hg : Good p S.learn body o from fun Q hQ hr hv hn hb hc =>
    learn_sound hd (hg Q hQ hr hv hn hb hc)
  split at h
  · simp only [bind_ok, pure_ok] at h
    obtain ⟨⟨o₁, _⟩, h₁, ⟨o₂, _⟩, h₂, rfl⟩ := h
    intro Q hQ hr hv hn hb hc
    exact .cases (φ := φ)
      (ih h₁ Q hQ hr hv.left (fun t ht => hn t (List.mem_append_left _ ht))
        (fun t ht => hb t (List.mem_append_left _ ht)) fun t ht => hc t (List.mem_append_left _ ht))
      (ih h₂ Q hQ hr hv.right (fun t ht => hn t (List.mem_append_right _ ht))
        (fun t ht => hb t (List.mem_append_right _ ht)) fun t ht => hc t (List.mem_append_right _ ht))
  · simp only [bind_ok, pure_ok] at h
    obtain ⟨⟨o₁, _⟩, h₁, rfl⟩ := h
    exact ih h₁

theorem flow_good {p : Setup κ} : ∀ {fuel c cmd hs o hs'},
    flow p fuel c cmd hs = .ok (o, hs') → Good p c cmd o
  | 0, _, _, _, _, _, h => by simp [flow] at h
  | fuel + 1, c, cmd, hs, o, hs', h => by
    have ih := @flow_good p fuel
    unfold flow at h
    split at h
    · simp only [Except.ok.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact fun Q _ _ hv _ _ _ => .absurd (ask_sound hv)
    · split at h
      · simp only [Except.ok.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        exact fun Q _ _ _ hn _ _ => .skip (hn c (List.mem_cons_self ..))
      · simp only [Except.ok.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        exact fun Q _ _ _ _ hb _ => .brk (hb c (List.mem_cons_self ..))
      · simp only [Except.ok.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        exact fun Q _ _ _ _ _ hc => .cont (hc c (List.mem_cons_self ..))
      · exact fun Q _ _ _ _ _ _ => .raise
      · simp only [bind_ok, need_ok, pure_ok, Prod.mk.injEq] at h
        obtain ⟨τ, hτ, os, ho, rfl, rfl⟩ := h
        intro Q _ hr hv _ _ _
        refine .ret hτ ?_
        rw [hr]
        have := askGoes_sound ho hv
        have he : (⟨c.n, c.facts, [(0, τ)]⟩ : CS).st = { c.st with env := upd (fun _ => none) 0 τ } := by
          simp only [CS.st]; congr 1
        rwa [← he]
      · simp only [bind_ok, need_ok, pure_ok, Prod.mk.injEq] at h
        obtain ⟨τ, hτ, rfl, rfl⟩ := h
        exact fun Q _ _ _ hn _ _ => .set hτ (CS.set_st .. ▸ hn _ (List.mem_cons_self ..))
      · simp only [bind_ok, need_ok, pure_ok, Prod.mk.injEq] at h
        obtain ⟨φ, hφ, rfl, rfl⟩ := h
        exact fun Q _ _ _ hn _ _ => .assert hφ (hn _ (List.mem_cons_self ..))
      · simp only [bind_ok, pure_ok, Prod.mk.injEq] at h
        obtain ⟨⟨c', os, hs₁⟩, h', rfl, rfl⟩ := h
        exact fun Q hQ _ hv hn _ _ => callStep_sound h' hQ hv (hn _ (List.mem_cons_self ..))
      · simp only [bind_ok, need_ok] at h
        obtain ⟨φ, hφ, h⟩ := h
        split at h <;> simp only [bind_ok, pure_ok, Prod.mk.injEq] at h <;>
          obtain ⟨⟨o₁, _⟩, h₁, ⟨o₂, _⟩, h₂, rfl, rfl⟩ := h <;>
          exact cases_ite hφ (ih h₁) (ih h₂)
      · split at h
        · simp only [bind_ok, need_ok, pure_ok, Prod.mk.injEq] at h
          obtain ⟨φ, hφ, ⟨o₁, _⟩, h₁, ⟨o₂, _⟩, h₂, rfl, rfl⟩ := h
          exact fun Q hQ hr hv hn hb hc =>
            .split (cases_ite hφ (ih h₁) (ih h₂) Q hQ hr hv hn hb hc)
        · exact flowSeq_good ih h
      · exact flowSeq_good ih h
      · rename_i x y z body
        simp only [bind_ok, need_ok, check_ok, Bool.and_eq_true, decide_eq_true_eq] at h
        obtain ⟨a, ha, b, hb, I, _, _, ⟨hw, hn⟩, base, hbase, o₁, ho, step, hstep, h⟩ := h
        have ha : look c.env y = some (.int a) := by
          split at ha
          · rename_i a' hy; simp only [Option.some.injEq] at ha; subst ha; exact hy
          · exact absurd ha (by simp)
        have hb : look c.env z = some (.int b) := by
          split at hb
          · rename_i a' hy; simp only [Option.some.injEq] at hb; subst hb; exact hy
          · exact absurd hb (by simp)
        simp only [pure_ok, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        intro Q hQ hr hv hnorm _ _
        have hS := CS.set_st ((I.assume (.le (.lit 0) (.var c.n))).assume
          (.lt (plus (.var c.n) a) b)) x (.int (plus (.var c.n) a))
        have hI := CS.map_st I (.one c.n (plus (.lit 1) (.var c.n)))
        have hstep := goesAll_sound hstep hv.right.right
        rw [hI] at hstep
        refine .loop (I := I.st) (CS.wf_sound hw) hQ ha hb (askGoes_sound hbase hv.left) ?_
          (hnorm _ (List.mem_append_right _ (List.mem_cons_self ..)))
        rw [show c.st.n = c.n from rfl]
        refine hS ▸ loop_body ih ho _ ⟨hn, ?_, hn, ?_⟩ hr hv.right.left ?_ ?_ ?_
        · exact Nat.le_trans hQ.1 (Nat.le_of_lt hn)
        · exact Nat.le_trans hQ.2.2.2 (Nat.le_of_lt hn)
        · exact fun t ht => hstep (t, _) (List.mem_map.2 ⟨t, List.mem_append_left _ ht, rfl⟩)
        · exact fun t ht => hnorm t (List.mem_append_left _ ht)
        · exact fun t ht => hstep (t, _) (List.mem_map.2 ⟨t, List.mem_append_right _ ht, rfl⟩)

/-! ## Functions and programs -/

def paramEnv (l : List Ty) : List (Nat × Ty) := (List.range l.length).zip l

theorem look_zip : ∀ (l : List Ty) (k x : Nat),
    look ((List.range' k l.length).zip l) (k + x) = l[x]?
  | [], k, x => by simp [look]
  | τ :: l, k, x => by
    simp only [List.length_cons, List.range'_succ, List.zip_cons_cons, look]
    cases x with
    | zero => simp
    | succ x =>
      have := look_zip l (k + 1) x
      rw [ite_eq_right (by omega), show k + (x + 1) = k + 1 + x by omega, this]
      simp

def Sig.entryC (s : Sig) : CS := ⟨s.n, s.requires, paramEnv s.params⟩

theorem Sig.entryC_st (s : Sig) : s.entryC.st = s.entry := by
  simp only [CS.st, Sig.entryC, Sig.entry, paramEnv]
  congr 1
  funext x
  have := look_zip s.params 0 x
  simpa [List.range_eq_range'] using this

def Sig.exitC (s : Sig) : CS := ⟨s.n + s.ex, s.ensures, [(0, s.ret)]⟩

/-- Checks a body against a signature. The code after its end can't be reached. -/
def checkFn (g : Guess κ) (inst : Nat → κ → Option Sig) (s : Sig) (body : Cmd) (hs : List Hint) :
    Except String (List Obl) := do
  let c := s.entryC
  check c.distinct "scope"
  let (o, _) ← flow ⟨g, inst, s.exitC, s.n⟩ 10000 c.learn body hs
  check (o.norm.isEmpty && o.brk.isEmpty && o.cont.isEmpty) "the end of the body can be reached"
  return o.obls

theorem checkFn_sound {g : Guess κ} {inst s body hs os}
    (h : checkFn g inst s body hs = .ok os) (hv : Valid os) :
    Typed semantic (fun f s => ∃ k, inst f k = some s) s.entry body s.exit := by
  simp only [checkFn, bind_ok, check_ok, pure_ok, Bool.and_eq_true, List.isEmpty_iff] at h
  obtain ⟨_, hd, ⟨o, _⟩, ho, _, ⟨⟨h₁, h₂⟩, h₃⟩, rfl⟩ := h
  rw [← Sig.entryC_st]
  have h₁ : o.norm = [] := h₁
  have h₂ : o.brk = [] := h₂
  have h₃ : o.cont = [] := h₃
  have hr : s.exit.ret = ⟨s.n, s.exitC.st⟩ := by
    simp only [Sig.exit, Sig.exitC, CS.st]; congr 2
  exact learn_sound hd (flow_good ho s.exit
    ⟨Nat.zero_le _, Nat.zero_le _, Nat.zero_le _, Nat.le_refl _⟩ hr hv
    (by simp [h₁]) (by simp [h₂]) (by simp [h₃]))

/-- **What a yes means.** Say a program's functions each have the signature that
inst gives for any k: those that are checked have a body that checkFn accepts with
valid obligations, and the others behave as their signatures say. Then the program is
well typed, and `soundness` applies to it. -/
theorem program_ok {g : Guess κ} {inst : Nat → κ → Option Sig} {P : Program}
    (hc : ∀ f k s body, inst f k = some s → P.fn f = some body →
      ∃ hs os, checkFn g inst s body hs = .ok os ∧ Valid os)
    (hp : ∀ f k s, inst f k = some s → P.fn f = none → Conforms (P.prim f) s) :
    ProgramOk semantic (fun f s => ∃ k, inst f k = some s) P := by
  rintro f s ⟨k, hk⟩
  split
  · rename_i body hb
    obtain ⟨hs, os, h, hv⟩ := hc f k s body hk hb
    exact checkFn_sound h hv
  · rename_i hb
    exact hp f k s hk hb

end ShapeCalculus
