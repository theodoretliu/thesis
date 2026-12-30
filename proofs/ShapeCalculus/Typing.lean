import ShapeCalculus.Semantics

/-!
# The type system

`Typed O Σ S c Q`: from the symbolic state S, the command c can't go wrong, and
each way out of it is in the state that Q gives for it. A state has the facts
the solver may use and the locals' types. Everything asked of the solver goes
through the oracle `O.proves`, of which only soundness is assumed.
-/

namespace ShapeCalculus

/-- The solver: whatever it proves from some facts holds wherever they do. An
`unknown` or a timeout is just something that isn't proved. -/
structure Oracle where
  proves : List Fact → Fact → Prop
  sound : ∀ {Φ φ}, proves Φ φ → ∀ ρ : Valn, (∀ ψ ∈ Φ, ψ.holds ρ) → φ.holds ρ

/-- Entailment itself is an oracle, so the assumption can be met. -/
def semantic : Oracle where
  proves Φ φ := ∀ ρ : Valn, (∀ ψ ∈ Φ, ψ.holds ρ) → φ.holds ρ
  sound h := h

/-- A function's type. Its variables below n are universal, and the next ex are
existential: `ensures` and `ret` may use them. -/
structure Sig where
  n : Nat
  params : List Ty
  requires : List Fact
  ex : Nat
  ensures : List Fact
  ret : Ty

/-- Each function has any number of signatures: overloads, a check per case of a
flag, or a family such as sum's, one for each rank and axis. -/
abbrev Sigs := Nat → Sig → Prop

/-- A symbolic state: the number of variables in scope, facts, locals' types. -/
structure State where
  n : Nat
  facts : List Fact
  env : Nat → Option Ty

def State.wf (S : State) : Prop :=
  (∀ φ ∈ S.facts, φ.scoped S.n) ∧ ∀ x τ, S.env x = some τ → τ.scoped S.n

def State.assume (S : State) (φ : Fact) : State := { S with facts := φ :: S.facts }

def State.set (S : State) (x : Nat) (τ : Ty) : State :=
  { S with env := upd S.env x τ }

def State.sub (S : State) (σ : Subst) : State :=
  { S with facts := S.facts.map (·.sub σ), env := fun x => (S.env x).map (·.sub σ) }

/-- A state for a way out. Its variables below b are those in scope where the
command started; the others are its own, and are existential. -/
structure Exit where
  b : Nat
  st : State

/-- Where a command may end: past its end, at a break, at a continue, and at a
return, whose value is the state's local 0. -/
structure Post where
  norm : Exit
  brk : Exit
  cont : Exit
  ret : Exit

def Post.within (Q : Post) (n : Nat) : Prop :=
  Q.norm.b ≤ n ∧ Q.brk.b ≤ n ∧ Q.cont.b ≤ n ∧ Q.ret.b ≤ n

section
variable (O : Oracle)

/-- `Le Φ τ τ'`: given the facts, a value of τ is one of τ'. -/
inductive Le (Φ : List Fact) : Ty → Ty → Prop
  | arr {s t} : O.proves Φ (.seq s t) → Le Φ (.arr s) (.arr t)
  | shp {s t} : O.proves Φ (.seq s t) → Le Φ (.shp s) (.shp t)
  | int {a b} : O.proves Φ (.eq a b) → Le Φ (.int a) (.int b)
  | intU {a} : Le Φ (.int a) .intU
  | intUU : Le Φ .intU .intU
  | unit : Le Φ .unit .unit
  | pair {a b a' b'} : Le Φ a a' → Le Φ b b' → Le Φ (.pair a b) (.pair a' b')
  | some {a b} : Le Φ a b → Le Φ a (.opt b)
  | none {b} : Le Φ .unit (.opt b)
  | opt {a b} : Le Φ a b → Le Φ (.opt a) (.opt b)
  | list {a b s t} : O.proves Φ (.eq a b) → O.proves Φ (.seq s t) →
      Le Φ (.list a s) (.list b t)
  | nil {a b s t} : O.proves Φ (.eq a (.lit 0)) → O.proves Φ (.eq b (.lit 0)) →
      Le Φ (.list a s) (.list b t)

/-- `Goes S X`: S is one of the states X describes, for a choice θ of X's own
variables in terms of S's. Joins, invariants and returns are all this. -/
def Goes (S : State) (X : Exit) : Prop :=
  ∃ θ : Subst, (∀ x, x < X.b → θ.d x = .var x ∧ θ.l x = [.lst x]) ∧
    (∀ φ ∈ X.st.facts, O.proves S.facts (φ.sub θ)) ∧
    ∀ x τ, X.st.env x = some τ → ∃ τ', S.env x = some τ' ∧ Le O S.facts τ' (τ.sub θ)

end

def Rhs.ty (Γ : Nat → Option Ty) : Rhs → Option Ty
  | var y => Γ y
  | lit k => some (.int (.lit k))
  | unit => some .unit
  | pair y z =>
    match Γ y, Γ z with
    | some a, some b => some (.pair a b)
    | _, _ => none
  | fst y => match Γ y with | some (.pair a _) => some a | _ => none
  | snd y => match Γ y with | some (.pair _ b) => some b | _ => none

def cmpFact (Γ : Nat → Option Ty) (y z : Nat) (f : Dim → Dim → Fact) : Option Fact :=
  match Γ y, Γ z with
  | some (.int a), some (.int b) => some (f a b)
  | _, _ => none

def bothF (f : Fact → Fact → Fact) : Option Fact → Option Fact → Option Fact
  | some a, some b => some (f a b)
  | _, _ => none

/-- What a test says, if it's about ints of known value. -/
def Test.fact (Γ : Nat → Option Ty) : Test → Option Fact
  | le y z => cmpFact Γ y z .le
  | lt y z => cmpFact Γ y z .lt
  | eq y z => cmpFact Γ y z .eq
  | not b => (b.fact Γ).map .not
  | and a b => bothF .and (a.fact Γ) (b.fact Γ)
  | or a b => bothF .or (a.fact Γ) (b.fact Γ)

/-- What holds of any value of a type: sizes are natural numbers. -/
inductive Known : Ty → Fact → Prop
  | arr {s} : Known (.arr s) (.nneg s)
  | len {e s} : Known (.list e s) (.le (.lit 0) e)
  | fst {a b φ} : Known a φ → Known (.pair a b) φ
  | snd {a b φ} : Known b φ → Known (.pair a b) φ

/-- σ for a signature's universal variables, and fresh ones for the others. -/
def Subst.fresh (σ : Subst) (m n : Nat) : Subst :=
  ⟨fun x => if x < m then σ.d x else .var (n + (x - m)),
   fun A => if A < m then σ.l A else [.lst (n + (A - m))]⟩

def Subst.scoped (σ : Subst) (m n : Nat) : Prop :=
  ∀ x, x < m → (σ.d x).scoped n ∧ scopedS n (σ.l x)

/-- After x = f(ys), for f's signature s at σ. -/
def State.after (S : State) (x : Nat) (s : Sig) (σ : Subst) : State :=
  let σ' := σ.fresh s.n S.n
  ⟨S.n + s.ex, s.ensures.map (·.sub σ') ++ S.facts, upd S.env x (s.ret.sub σ')⟩

/-- Replaces the variable i by an expression. -/
def Subst.one (i : Nat) (e : Dim) : Subst :=
  ⟨fun x => if x = i then e else .var x, fun A => [.lst A]⟩

inductive Typed (O : Oracle) (G : Sigs) : State → Cmd → Post → Prop
  | skip {S Q} : Goes O S Q.norm → Typed O G S .skip Q
  | brk {S Q} : Goes O S Q.brk → Typed O G S .brk Q
  | cont {S Q} : Goes O S Q.cont → Typed O G S .cont Q
  | raise {S Q} : Typed O G S .raise Q
  | ret {S Q y τ} : S.env y = some τ →
      Goes O { S with env := upd (fun _ => none) 0 τ } Q.ret → Typed O G S (.ret y) Q
  | set {S Q x r τ} : r.ty S.env = some τ → Goes O (S.set x τ) Q.norm →
      Typed O G S (.set x r) Q
  | assert {S Q b φ} : b.fact S.env = some φ → Goes O (S.assume φ) Q.norm →
      Typed O G S (.assert b) Q
  | seq {S Q a b M} : Q.within S.n →
      Typed O G S a { Q with norm := ⟨S.n, M⟩ } → Typed O G M b Q →
      Typed O G S (.seq a b) Q
  | ite {S Q b c₁ c₂ φ} : b.fact S.env = some φ →
      Typed O G (S.assume φ) c₁ Q → Typed O G (S.assume (.not φ)) c₂ Q →
      Typed O G S (.ite b c₁ c₂) Q
  /-- Where no one state describes both branches, as when they give an array
  different ranks, what follows is checked after each. It goes after the last
  command of a branch, so if that's one of these too, after each of its branches. -/
  | split {S Q b c₁ c₂ c} : Typed O G S (.ite b (c₁.andThen c) (c₂.andThen c)) Q →
      Typed O G S (.seq (.ite b c₁ c₂) c) Q
  /-- The arguments and requires are checked for some choice σ of f's variables.
  Its body isn't looked at. -/
  | call {S Q x f ys s σ} : G f s → S.wf → σ.scoped s.n S.n → Q.norm.b ≤ S.n →
      All2 (fun y p => ∃ τ, S.env y = some τ ∧ Le O S.facts τ (p.sub σ))
        ys s.params →
      (∀ φ ∈ s.requires, O.proves S.facts (φ.sub σ)) →
      Goes O (S.after x s σ) Q.norm → Typed O G S (.call x f ys) Q
  /-- I is the state at the start of iteration i = `var S.n`, for any i. It holds
  at i = 0 (checked outside the loop), the body takes it from i to i + 1, whether
  it falls off its end or continues, and Q follows from it at the last i, and from
  every break. -/
  | loop {S Q x y z c a b} {I : State} : S.wf → Q.within S.n →
      S.env y = some (.int a) → S.env z = some (.int b) →
      Goes O S ⟨S.n, I.assume (.eq (.var S.n) (.lit 0))⟩ →
      Typed O G
        (((I.assume (.le (.lit 0) (.var S.n))).assume
          (.lt (.bin .add a (.var S.n)) b)).set x (.int (.bin .add a (.var S.n)))) c
        { norm := ⟨S.n + 1, I.sub (.one S.n (.bin .add (.var S.n) (.lit 1)))⟩
          cont := ⟨S.n + 1, I.sub (.one S.n (.bin .add (.var S.n) (.lit 1)))⟩
          brk := Q.norm
          ret := Q.ret } →
      Goes O
        (((I.assume (.le (.lit 0) (.var S.n))).assume
          (.le b (.bin .add a (.var S.n)))).assume
          (.or (.eq (.var S.n) (.lit 0)) (.eq (.bin .add a (.var S.n)) b))) Q.norm →
      Typed O G S (.loop x y z c) Q
  /-- A command may be checked once where a fact holds and once where it doesn't. -/
  | cases {S c Q φ} : Typed O G (S.assume φ) c Q → Typed O G (S.assume (.not φ)) c Q →
      Typed O G S c Q
  /-- Code that can't run isn't checked. -/
  | absurd {S c Q} : O.proves S.facts .ff → Typed O G S c Q
  | weaken {S S' c Q b} : Q.within b → Goes O S ⟨b, S'⟩ → Typed O G S' c Q →
      Typed O G S c Q
  | known {S c Q x τ φ} : S.env x = some τ → Known τ φ → Typed O G (S.assume φ) c Q →
      Typed O G S c Q
  /-- A shape with a dim is its first dim and the rest. -/
  | unfoldL {S c Q s} : S.wf → scopedS S.n s → Q.within S.n →
      O.proves S.facts (.le (.lit 1) (rankE s)) →
      Typed O G ⟨S.n + 1, .seq s [.dim (.var S.n), .lst S.n] :: S.facts, S.env⟩ c Q →
      Typed O G S c Q
  | unfoldR {S c Q s} : S.wf → scopedS S.n s → Q.within S.n →
      O.proves S.facts (.le (.lit 1) (rankE s)) →
      Typed O G ⟨S.n + 1, .seq s [.lst S.n, .dim (.var S.n)] :: S.facts, S.env⟩ c Q →
      Typed O G S c Q

/-! ## Programs -/

/-- Where a body starts: its variables are its own, so what's proved holds
whatever they are. -/
def Sig.entry (s : Sig) : State := ⟨s.n, s.requires, fun x => s.params[x]?⟩

def nowhere : Exit := ⟨0, ⟨0, [.ff], fun _ => none⟩⟩

/-- Where it ends: at a return of what the signature promises. -/
def Sig.exit (s : Sig) : Post :=
  { norm := nowhere, brk := nowhere, cont := nowhere
    ret := ⟨s.n, ⟨s.n + s.ex, s.ensures, upd (fun _ => none) 0 s.ret⟩⟩ }

/-- What's assumed of a stub: the primitive accepts all that its signature does,
and returns what it says. -/
def Conforms (p : Prim) (s : Sig) : Prop :=
  ∀ ρ vs, All2 (fun v τ => Ty.has ρ τ v) vs s.params →
    (∀ φ ∈ s.requires, φ.holds ρ) →
    p.dom vs ∧ ∀ v, p.out vs v →
      ∃ ρ', Agree s.n ρ ρ' ∧ (∀ φ ∈ s.ensures, φ.holds ρ') ∧ s.ret.has ρ' v

/-- Each body is checked once for each of its signatures, given all signatures;
primitives conform to theirs. -/
def ProgramOk (O : Oracle) (G : Sigs) (P : Program) : Prop :=
  ∀ f s, G f s →
    match P.fn f with
    | some c => Typed O G s.entry c s.exit
    | none => Conforms (P.prim f) s

end ShapeCalculus
