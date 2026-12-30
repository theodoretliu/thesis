import Confirm.Guess

/-!
# confirm PROGRAM DERIVATION

Reads a program in the checker's IR, and the hints `shapecheck --derivation` gives
for it, and says of each function whether its body has its signature:

- `yes`: `confirm` accepted it, and what that left was unsatisfiable to Z3. By
  `confirmed`, the body then can't go wrong, as long as the functions it calls
  behave as their signatures say. What it's *given* are the requires that the checker
  inferred, which callers have to prove as they do the declared ones.
- `no`: a step of the derivation doesn't check.
- `not covered`: it uses something that this doesn't model.

Outside the proof: reading the program (`IR.lean`), its translation (`Elab.lean`,
`Sigs.lean`), and the printing for Z3 below, with Z3's answers.
-/

open Lean ShapeCalculus Confirm

/-! ## Printing for Z3 -/

def smtInt (k : Int) : String := if k < 0 then s!"(- {-k})" else s!"{k}"

def smtDim : Dim → String
  | .var x => s!"v{x}"
  | .lit k => smtInt k
  | .bin o a b =>
    let a := smtDim a
    let b := smtDim b
    match o with
    | .add => s!"(+ {a} {b})"
    | .sub => s!"(- {a} {b})"
    | .mul => s!"(* {a} {b})"
    | .div => s!"(div {a} {b})"
    | .min => s!"(ite (<= {a} {b}) {a} {b})"
    | .max => s!"(ite (<= {a} {b}) {b} {a})"
  | .prod A => s!"p{A}"
  | .rank A => s!"r{A}"

def smtFact : Fact → Option String
  | .ff => some "false"
  | .le a b => some s!"(<= {smtDim a} {smtDim b})"
  | .lt a b => some s!"(< {smtDim a} {smtDim b})"
  | .eq a b => some s!"(= {smtDim a} {smtDim b})"
  | .not p => do some s!"(not {← smtFact p})"
  | .and p q => do some s!"(and {← smtFact p} {← smtFact q})"
  | .or p q => do some s!"(or {← smtFact p} {← smtFact q})"
  | .imp p q => do some s!"(=> {← smtFact p} {← smtFact q})"
  | .seq .. | .nneg _ => none

def dimNames : Dim → List String
  | .var x => [s!"v{x}"]
  | .prod A => [s!"p{A}"]
  | .rank A => [s!"r{A}"]
  | .bin _ a b => dimNames a ++ dimNames b
  | .lit _ => []

def factNames : Fact → List String
  | .le a b | .lt a b | .eq a b => dimNames a ++ dimNames b
  | .not p => factNames p
  | .and p q | .or p q | .imp p q => factNames p ++ factNames q
  | _ => []

/-- A question whose answer is unsat if the obligation is valid. -/
def smtObl (o : Obl) : Option String := do
  let goal ← smtFact o.goal
  let hyps := o.hyps.filterMap smtFact
  let names := ((o.goal :: o.hyps).flatMap factNames).eraseDups
  some (String.intercalate "\n"
    (names.map (fun x => s!"(declare-const {x} Int)") ++ hyps.map (fun h => s!"(assert {h})")
      ++ [s!"(assert (not {goal}))", "(check-sat)"]))

/-- Which of the questions Z3 says are unsat. Each is asked after a reset. -/
def askZ3 (z3 : String) (ms : Nat) (qs : List String) (keep : Option String) :
    IO (List Bool) := do
  if qs.isEmpty then return []
  let text := String.intercalate "\n" (qs.zipIdx.map fun (q, i) =>
    s!"(reset)\n(set-option :timeout {ms})\n(echo \"#{i}\")\n{q}") ++ "\n"
  let run (path : String) : IO String := return (← IO.Process.output
    { cmd := z3, args := #["-smt2", path] }).stdout
  let out ← match keep with
    | some path => do
      IO.FS.writeFile path text
      run path
    | none => IO.FS.withTempFile fun h path => do
      h.putStr text
      h.flush
      run path.toString
  let lines := out.splitOn "\n"
  return qs.zipIdx.map fun (_, i) => (lines.zip (lines.drop 1)).contains (s!"#{i}", "unsat")

/-- The hyps about what an obligation's goal is about, for `Obl.tries`. -/
def near (o : Obl) (φ : Fact) : Bool :=
  let names := factNames o.goal
  -- and about what those equal
  let more := o.hyps.flatMap fun
    | .eq (.var x) e | .eq e (.var x) =>
      if names.contains s!"v{x}" then dimNames e else []
    | _ => []
  let names := names ++ more
  let own := factNames φ
  !own.isEmpty && own.all names.contains

/-- e's normal form, where a quotient by a dim that's positive is written in one way, as
the checker does (`floor_div` in typing.ml): (n * k + a) / n is k + a / n, and -a / n is
-1 - (a - 1) / n. -/
partial def written (E : List (Nat × Dim)) : Dim → Poly
  | .bin .div a n =>
    let p := written E a
    match (written E n) with
    | [(1, f :: fs)] =>
      let less (m : List Dim) : Option (List Dim) :=
        (f :: fs).foldl (fun m g => m.bind fun m => if m.contains g then some (m.erase g) else none) (some m)
      let ks := p.filterMap fun (k, m) => (less m).map (k, ·)
      let left := p.filter fun (_, m) => (less m).isNone
      let over (p : Poly) : Poly := [(1, [.bin .div p.dim n])]
      let rest : Poly := match left.find? (!·.2.isEmpty) with
        | none => if left.isEmpty then [] else over left
        | some (k, _) =>
          if k < 0 then addP (constP (-1)) (scaleP (-1) [] (over (addP (scaleP (-1) [] left) (constP (-1)))))
          else over left
      addP (ks.foldl (fun p (k, m) => insP k m p) []) rest
    | n => opP .div p n
  | .bin .add a b => addP (written E a) (written E b)
  | .bin .sub a b => addP (written E a) (scaleP (-1) [] (written E b))
  | .bin .mul a b => mulP (written E a) (written E b)
  | .bin o a b => opP o (written E a) (written E b)
  | .var x => match E.lookup x with
    | some e => written (E.filter (·.1 != x)) e
    | none => [(1, [.var x])]
  | e => e.poly

def quotientsIn : Dim → List (Dim × Dim)
  | .bin o a b => (if o matches .div && !(b matches .lit _) then [(a, b)] else []) ++ quotientsIn a ++ quotientsIn b
  | _ => []

partial def dimsIn : Fact → List Dim
  | .le a b | .lt a b | .eq a b => [a, b]
  | .not p => dimsIn p
  | .and p q | .or p q | .imp p q => dimsIn p ++ dimsIn q
  | _ => []

/-- A guess at each quotient that an obligation mentions, for `Obl.tries`. What a dim is
if a branch ran counts too: often it's that anyway, as when t is padded if it has to be. -/
def quotients (o : Obl) : List (Dim × Dim × Dim) :=
  let E := eqs o.hyps
  let branches := eqs (o.hyps.filterMap fun | .imp _ (.eq a b) => some (.eq a b) | _ => none)
  let qs := ((o.goal :: o.hyps).flatMap dimsIn).flatMap quotientsIn |>.eraseDups
  let guess (E : List (Nat × Dim)) := qs.filterMap fun (a, n) =>
    let e := Dim.bin .div a n
    let q := (written E e).dim
    if q = e then none else some (a, n, q)
  (guess (E ++ branches) ++ guess (E ++ branches.reverse)).eraseDups

/-! ## Verdicts -/

inductive Verdict
  | yes
  | no (why : String)
  | notCovered (why : String)

structure Result where
  name : String
  verdict : Verdict
  /-- obligations, and those that were left for Z3 -/
  total : Nat := 0
  asked : List Obl := []
  calls : List Nat := []
  given : List String := []

def calls : Cmd → List Nat
  | .seq a b | .ite _ a b => calls a ++ calls b
  | .loop _ _ _ c => calls c
  | .call _ f _ => [f]
  | _ => []

def notCovered? (m : String) : Option String :=
  if m.startsWith "not covered: " then some ((m.drop 13).toString) else none

def check (fs : Array Callee) (f : Fn) : Result := Id.run do
  let fail (v : Verdict) : Result := { name := f.name, verdict := v }
  match f.code with
  | .error m => return fail (match notCovered? m with | some m => .notCovered m | none => .no m)
  | .ok (s, c) =>
    let some claim := f.claim | return fail (.no "there's no derivation of it")
    if !claim.accepted then return fail (.no "the checker rejects it")
    if !claim.assumed.isEmpty then
      return fail (.notCovered s!"it assumes {", ".intercalate claim.assumed}")
    let loc (x : String) := (f.names.idxOf? x).getD firstTemp.pred
    match claim.hints.mapM (Read.hint loc) with
    | .error m => return fail (.no s!"its derivation can't be read: {m}")
    | .ok hs =>
      match confirm (guess fs 4) (inst fs) s c hs with
      | .error m => return fail (match notCovered? m with | some m => .notCovered m | none => .no m)
      | .ok (ls, n) =>
        return { name := f.name, verdict := .yes, total := n, asked := ls, calls := (calls c).eraseDups,
                 given := f.given.map (·.show) }

structure Args where
  files : List String := []
  z3 : String := "z3"
  ms : Nat := 10000
  smt : Option String := none
  json : Bool := false
  verbose : Bool := false

def parse : List String → Args → Except String Args
  | [], a => return a
  | "--z3" :: p :: l, a => parse l { a with z3 := p }
  | "--timeout" :: n :: l, a =>
    match n.toNat? with
    | some ms => parse l { a with ms }
    | none => throw "--timeout takes a number of milliseconds"
  | "--smt" :: p :: l, a => parse l { a with smt := some p }
  | "--json" :: l, a => parse l { a with json := true }
  | "--verbose" :: l, a => parse l { a with verbose := true }
  | f :: l, a => if f.startsWith "--" then throw s!"unknown option {f}"
    else parse l { a with files := a.files ++ [f] }

def main (args : List String) : IO UInt32 := do
  let usage := "usage: confirm PROGRAM DERIVATION [--z3 PATH] [--timeout MS] [--smt FILE] [--json] [--verbose]"
  let a ← match parse args {} with
    | .ok a => pure a
    | .error m => IO.eprintln s!"confirm: {m}\n{usage}"; return 2
  let [prog, deriv] := a.files | IO.eprintln usage; return 2
  let read {α : Type} (path : String) (f : Json → Except String α) : IO (Except String α) := do
    return (Json.parse (← IO.FS.readFile path)).bind f
  let p ← match ← read prog Read.program with
    | .ok p => pure p
    | .error m => IO.eprintln s!"confirm: {prog}: {m}"; return 2
  let cs ← match ← read deriv Read.claims with
    | .ok cs => pure cs
    | .error m => IO.eprintln s!"confirm: {deriv}: {m}"; return 2
  let (fs, fns) := elaborate p cs
  let results := (fns.filter (·.hasBody)).map (check fs)
  let qs := results.flatMap (·.asked)
  let texts := (qs.map smtObl)
  let distinct := (texts.filterMap id).eraseDups
  let quick := min a.ms 3000
  let answers ← askZ3 a.z3 quick distinct a.smt
  let mut proved := (distinct.zip answers).filterMap fun (q, ok) => if ok then some q else none
  let shown (proved : List String) (o : Obl) : Bool := (smtObl o).any proved.contains
  let done (proved : List String) (ways : List (List Obl)) : Bool := ways.any (·.all (shown proved))
  -- those that it gave up on, asked in other ways, and at last again with more time
  let mut left := (qs.filter fun o => !shown proved o).map fun o => [o] :: o.tries near quotients
  let mut asked := distinct
  for k in List.range ((left.map (·.length)).foldl max 0) do
    let texts := (left.flatMap fun ways => (ways.getD k []).filterMap smtObl).eraseDups
    let new := texts.filter (!asked.contains ·)
    let answers ← askZ3 a.z3 quick new none
    proved := proved ++ (new.zip answers).filterMap fun (q, ok) => if ok then some q else none
    asked := asked ++ new
    left := left.filter (!done proved ·)
  if quick < a.ms then
    let texts := (left.flatMap fun ways => (ways.headD []).filterMap smtObl).eraseDups
    let answers ← askZ3 a.z3 a.ms texts none
    proved := proved ++ (texts.zip answers).filterMap fun (q, ok) => if ok then some q else none
  let known := proved
  let results := results.map fun r =>
    match r.asked.find? fun o => !done known ([o] :: o.tries near quotients) with
    | some o => { r with verdict := .no s!"a step isn't proved: {(smtFact o.goal).getD "?"}" }
    | none => r
  -- the user's functions it calls that aren't confirmed: a group is if its cases are
  let okay (n : String) : Bool :=
    let rs := results.filter fun r =>
      r.name == n || (fns.any fun f => f.name == r.name && f.group == some n)
    !rs.isEmpty && rs.all fun r => r.verdict matches .yes
  let relies (r : Result) : List String := r.calls.filterMap fun i =>
    match fs[i]? with
    | some (Callee.decl n _ _ _ _) => if fns.any (·.name == n) && !okay n then some n else none
    | _ => none
  for r in results do
    let (word, why) := match r.verdict with
      | .yes => ("yes", none)
      | .no m => ("no", some m)
      | .notCovered m => ("not covered", some m)
    let rs := if r.verdict matches .yes then relies r else []
    if a.json then
      IO.println (Json.mkObj [("name", .str r.name), ("verdict", .str word),
        ("why", (why.map Json.str).getD .null), ("obligations", r.total),
        ("z3", r.asked.length), ("relies", .arr (rs.map Json.str).toArray),
        ("given", .arr (r.given.map Json.str).toArray)]).compress
    else
      let detail := match why with
        | some m => s!": {m}"
        | none => s!" ({r.total} obligations, {r.asked.length} left to Z3)" ++
          (if r.given.isEmpty then "" else s!", given {", ".intercalate r.given}") ++
          if rs.isEmpty then "" else s!", if {", ".intercalate rs} is right"
      IO.println s!"{r.name}: {word}{detail}"
      if a.verbose then for o in r.asked do IO.println ((smtObl o).getD "?")
  return if results.all fun r => r.verdict matches .yes then 0 else 1
