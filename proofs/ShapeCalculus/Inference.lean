import ShapeCalculus.Soundness

/-!
# Inferred preconditions

The checker finds requires that a body needs, adds them to its signature, and
checks again, until a round adds nothing. That last round is an ordinary check of
every body against the signatures with everything that was added. So nothing about
how the facts were found matters: `inferred_sound` holds for any `inf`.
-/

namespace ShapeCalculus

/-- s, also requiring what was inferred. -/
def Sig.also (s : Sig) (φs : List Fact) : Sig := { s with requires := s.requires ++ φs }

/-- Every function's signatures with what was inferred for them. -/
def Sigs.also (G : Sigs) (inf : Nat → Sig → List Fact) : Sigs :=
  fun f s => ∃ s₀, G f s₀ ∧ s = s₀.also (inf f s₀)

/-- A stub that conforms still does if callers must prove more. -/
theorem Conforms.also {p : Prim} {s : Sig} (h : Conforms p s) (φs : List Fact) :
    Conforms p (s.also φs) :=
  fun ρ vs hv hr => h ρ vs hv fun φ hφ => hr φ (List.mem_append_left _ hφ)

/-- If the last round checks, then a function is sound for the arguments that meet
its declared requires and the inferred ones. -/
theorem inferred_sound {O : Oracle} {G : Sigs} {P : Program} {inf : Nat → Sig → List Fact}
    (hlib : ∀ f s, G f s → P.fn f = none → Conforms (P.prim f) s)
    (hlast : ∀ f s c, G f s → P.fn f = some c →
      Typed O (G.also inf) (s.also (inf f s)).entry c (s.also (inf f s)).exit)
    {f : Nat} {s : Sig} {c : Cmd} (hG : G f s) (hf : P.fn f = some c)
    {ρ : Valn} {vs : List Value} (hvs : All2 (fun v τ => Ty.has ρ τ v) vs s.params)
    (hreq : ∀ φ ∈ s.requires, φ.holds ρ) (hinf : ∀ φ ∈ inf f s, φ.holds ρ)
    {r : Cfg} (hr : Steps P (.run c (bind vs) .nil) r) :
    r ≠ .err ∧ (r.final ∨ ∃ r', Step P r r') ∧
    ∀ v, r = .fin v → ∃ ρ', Agree s.n ρ ρ' ∧ (∀ φ ∈ s.ensures, φ.holds ρ') ∧
      s.ret.has ρ' v := by
  have hP : ProgramOk O (G.also inf) P := by
    rintro f _ ⟨s, hs, rfl⟩
    cases h : P.fn f with
    | none => exact (hlib f s hs h).also _
    | some c => exact hlast f s c hs h
  exact soundness hP (s := s.also (inf f s)) ⟨s, hG, rfl⟩ hf hvs
    (fun φ hφ => (List.mem_append.1 hφ).elim (hreq φ) (hinf φ)) hr

/-- Calling through an instantiation: whatever is entailed about a signature's
variables is entailed about what a caller puts for them. -/
theorem entails_sub {Φ : List Fact} {φ : Fact} (h : semantic.proves Φ φ) (σ : Subst) :
    semantic.proves (Φ.map (·.sub σ)) (φ.sub σ) := fun _ hΦ =>
  (Fact.sub_holds ..).2 (h _ fun _ hψ =>
    (Fact.sub_holds ..).1 (hΦ _ (List.mem_map_of_mem hψ)))

end ShapeCalculus
