import Lean.Data.Json
import ShapeCalculus.Flow

/-!
# The checker's IR

What the Python frontend sends, read from its JSON (the format is in
`frontend/README.md`, and `checker/bin/ir_json.ml` is the checker's reader), and
the hints that `shapecheck --derivation` writes. This is trusted to read the
program right: nothing is proved of it. The hints aren't trusted.
-/

namespace Confirm
open Lean ShapeCalculus

/-- An index into a spread: a parameter's name, or a number. -/
abbrev Idx := String ⊕ Int

inductive Entry
  | id (x : String)
  | int (i : Int)
  | bin (o : Op) (a b : Entry)
  | spread (a : String)
  | broadcast (a : String)
  | broadcastDim (x : String)
  | broadcasted (l : List String)
  | drop (a : String) (l : List Idx)
  | keep (a : String) (l : List Idx)
  | permute (a : String) (l : List Idx)
  | swap (a : String) (i j : Idx)
  | setAt (a : String) (l : List Idx) (d : Entry)
  | insertAt (a : String) (i : Idx) (d : Entry)
  | prod (a : String)
  | rank (a : String)
  | index (a : String) (i : Idx)
deriving BEq, Repr, Inhabited

inductive Typ
  | array (l : List Entry)
  | shape (l : List Entry)
  | int
  | intExpr (e : Entry)
  | literal (i : Int)
  | tuple (l : List Typ)
  | optional (t : Typ)
deriving Repr, Inhabited

inductive Constr
  | eq (a b : Entry)
  | le (a b : Entry)
  | lt (a b : Entry)
  | broadcastsTo (a b : String)
  /-- the second holds if the first does -/
  | when (c p : Constr)
deriving BEq, Repr, Inhabited

def Entry.show : Entry → String
  | .id x => x
  | .int i => s!"{i}"
  | .bin o a b =>
    let op := match o with
      | .add => "+" | .sub => "-" | .mul => "*" | .div => "//" | .min => "min" | .max => "max"
    s!"({a.show} {op} {b.show})"
  | .prod a => s!"prod({a})"
  | .rank a => s!"rank({a})"
  | e => (repr e).pretty

def Constr.show : Constr → String
  | .eq a b => s!"{a.show} == {b.show}"
  | .le a b => s!"{a.show} <= {b.show}"
  | .lt a b => s!"{a.show} < {b.show}"
  | .broadcastsTo a b => s!"{a} broadcasts to {b}"
  | .when c p => s!"{p.show} if {c.show}"

/-- A constructor whose instances a method's ints come from: its name, and which of
its parameters is which of the method's. -/
structure Instance where
  init : String
  ints : List (String × String)
deriving Repr

structure Decl where
  params : List (String × Typ)
  ret : Typ
  requires : List Constr
  exist : List String
  ensures : List Constr
  invariant : List Constr
  instances : List Instance
deriving Repr, Inhabited

inductive CmpOp | lt | le | eq
deriving Repr, BEq

mutual
inductive Term
  | var (x : String)
  | lit (i : Int)
  | call (f : String) (l : List Term)
  | shape (l : List Term)
  | splat (t : Term)
  /-- an int that isn't modelled; those with the same key are the same one -/
  | opaque (key : Option String) (t : Term)
  | each
  | scalar
  | tuple (l : List Term)
  | list (l : List Term)
  | append (l x : Term)
  | stacked (l : Term)
  | slice (t : Term) (l : List Part)
  | ifte (c : Cond) (a b : Term)
inductive Part
  | range (a b c : Option Term)
  | point (i : Term)
  | points (l : List Term)
  /-- an array of ints -/
  | ints (i : Term)
  | mask (m : Term)
  | newAxis
  | rest
inductive Cond
  | cmp (o : CmpOp) (a b : Term)
  | not (c : Cond)
  | and (l : List Cond)
  | or (l : List Cond)
  | truth (t : Term)
end

instance : Inhabited Term := ⟨.each⟩

inductive Stmt
  | assign (x : String) (t : Term)
  | ret (t : Term)
  | unpack (l : List String) (t : Term)
  | assume (c : Constr)
  | assert (c : Cond)
  | cond (c : Cond) (a b : List Stmt)
  | raise
  /-- an error if it's reached -/
  | never
  | brk (l : List String)
  | cont (l : List String)
  | loop (carried : List (String × String)) (b : List Stmt)
  | range (x : String) (start stop : Term) (carried : List (String × String)) (b : List Stmt)

instance : Inhabited Stmt := ⟨.raise⟩

structure Lib where
  name : String
  overloads : List Decl

structure Func where
  name : String
  sig : Decl
  body : Option (List Stmt)
  group : Option String

structure Prog where
  env : List Lib
  funcs : List Func

/-! ## Reading it -/

namespace Read

abbrev R := Except String

def arr (j : Json) : R (List Json) := do return (← j.getArr?).toList

def listOf {α} (f : Json → R α) (j : Json) : R (List α) := do (← arr j).mapM f

/-- A node: its name, and the rest. -/
def node (j : Json) : R (String × List Json) := do
  match ← arr j with
  | t :: l => return (← t.getStr?, l)
  | [] => throw "an empty list where a node should be"

def bad {α} (what : String) (j : Json) : R α := throw s!"not {what}: {(j.compress.take 80)}"

def idx (j : Json) : R Idx :=
  match j with
  | .str s => return .inl s
  | j => return .inr (← j.getInt?)

def str (j : Json) : R String := j.getStr?

def opOf : String → Option Op
  | "Add" => some .add | "Sub" => some .sub | "Mul" => some .mul
  | "Div" => some .div | "Min" => some .min | "Max" => some .max
  | _ => none

partial def entry (j : Json) : R Entry := do
  let (t, l) ← node j
  match opOf t, t, l with
  | some o, _, [a, b] => return .bin o (← entry a) (← entry b)
  | _, "Id", [x] => return .id (← str x)
  | _, "Int", [i] => return .int (← i.getInt?)
  | _, "Spread", [a] => return .spread (← str a)
  | _, "Broadcast", [a] => return .broadcast (← str a)
  | _, "BroadcastDim", [a] => return .broadcastDim (← str a)
  | _, "Broadcasted", [l] => return .broadcasted (← listOf str l)
  | _, "Drop", [a, l] => return .drop (← str a) (← listOf idx l)
  | _, "Keep", [a, l] => return .keep (← str a) (← listOf idx l)
  | _, "Permute", [a, l] => return .permute (← str a) (← listOf idx l)
  | _, "Swap", [a, i, j] => return .swap (← str a) (← idx i) (← idx j)
  | _, "SetAt", [a, l, d] => return .setAt (← str a) (← listOf idx l) (← entry d)
  | _, "InsertAt", [a, i, d] => return .insertAt (← str a) (← idx i) (← entry d)
  | _, "Prod", [a] => return .prod (← str a)
  | _, "Rank", [a] => return .rank (← str a)
  | _, "Index", [a, i] => return .index (← str a) (← idx i)
  | _, _, _ => bad "a dim" j

partial def typ (j : Json) : R Typ := do
  match ← node j with
  | ("Array", [l]) => return .array (← listOf entry l)
  | ("ShapeType", [l]) => return .shape (← listOf entry l)
  | ("Int", []) => return .int
  | ("IntExpr", [e]) => return .intExpr (← entry e)
  | ("Literal", [i]) => return .literal (← i.getInt?)
  | ("Tuple", [l]) => return .tuple (← listOf typ l)
  | ("Optional", [t]) => return .optional (← typ t)
  | _ => bad "a type" j

partial def constr (j : Json) : R Constr := do
  match ← node j with
  | ("Eq", [a, b]) => return .eq (← entry a) (← entry b)
  | ("Le", [a, b]) => return .le (← entry a) (← entry b)
  | ("Lt", [a, b]) => return .lt (← entry a) (← entry b)
  | ("BroadcastsTo", [a, b]) => return .broadcastsTo (← str a) (← str b)
  | ("When", [c, p]) => return .when (← constr c) (← constr p)
  | _ => bad "a constraint" j

def pair {α β} (f : Json → R α) (g : Json → R β) (j : Json) : R (α × β) := do
  match ← arr j with
  | [a, b] => return (← f a, ← g b)
  | _ => bad "a pair" j

/-- A field that may be left out. -/
def field? {α} (j : Json) (name : String) (f : Json → R (List α)) : R (List α) :=
  match j.getObjVal? name with
  | .ok v => f v
  | .error _ => return []

def decl (j : Json) : R Decl := do
  let inst (j : Json) : R Instance := do
    return ⟨← str (← j.getObjVal? "init"), ← listOf (pair str str) (← j.getObjVal? "ints")⟩
  return { params := ← listOf (pair str typ) (← j.getObjVal? "params")
           ret := ← typ (← j.getObjVal? "ret")
           requires := ← listOf constr (← j.getObjVal? "requires")
           exist := ← listOf str (← j.getObjVal? "exists")
           ensures := ← listOf constr (← j.getObjVal? "ensures")
           invariant := ← field? j "invariant" (listOf constr)
           instances := ← field? j "instances" (listOf inst) }

def maybe {α} (f : Json → R α) (j : Json) : R (Option α) :=
  if j.isNull then return none else return some (← f j)

mutual
partial def term (j : Json) : R Term := do
  match ← node j with
  | ("Var", [x]) => return .var (← str x)
  | ("Lit", [i]) => return .lit (← i.getInt?)
  | ("Call", [f, l]) => return .call (← str f) (← listOf term l)
  | ("Shape", [l]) => return .shape (← listOf term l)
  | ("Splat", [t]) => return .splat (← term t)
  | ("Opaque", [_, k, t]) => return .opaque (← maybe str k) (← term t)
  | ("Each", _) => return .each
  | ("Scalar", []) => return .scalar
  | ("Tuple", [l]) => return .tuple (← listOf term l)
  | ("List", [l]) => return .list (← listOf term l)
  | ("Append", [l, x]) => return .append (← term l) (← term x)
  | ("Stacked", [l]) => return .stacked (← term l)
  | ("Slice", [t, l]) => return .slice (← term t) (← listOf part l)
  | ("If", [c, a, b]) => return .ifte (← cond c) (← term a) (← term b)
  | _ => bad "a term" j
partial def part (j : Json) : R Part := do
  match ← arr j with
  | [.str "Index", i] => return .point (← term i)
  | [.str "List", l] => return .points (← listOf term l)
  | [.str "Ints", i] => return .ints (← term i)
  | [.str "Mask", m] => return .mask (← term m)
  | [.str "NewAxis"] => return .newAxis
  | [.str "Rest"] => return .rest
  | [a, b, c] => return .range (← maybe term a) (← maybe term b) (← maybe term c)
  | _ => bad "an index item" j
partial def cond (j : Json) : R Cond := do
  match ← node j with
  | ("Lt", [a, b]) => return .cmp .lt (← term a) (← term b)
  | ("Le", [a, b]) => return .cmp .le (← term a) (← term b)
  | ("Eq", [a, b]) => return .cmp .eq (← term a) (← term b)
  | ("Not", [c]) => return .not (← cond c)
  | ("And", [l]) => return .and (← listOf cond l)
  | ("Or", [l]) => return .or (← listOf cond l)
  | ("Truth", [t]) => return .truth (← term t)
  | _ => bad "a condition" j
end

partial def stmt (j : Json) : R Stmt := do
  match ← node j with
  | ("At", [_, _, s]) => stmt s
  | ("Let", [x, t]) => return .assign (← str x) (← term t)
  -- the annotation isn't checked: it has no effect when the program runs
  | ("LetAnnot", [x, _, t]) => return .assign (← str x) (← term t)
  | ("Return", [t]) => return .ret (← term t)
  | ("Unpack", [l, t]) => return .unpack (← listOf str l) (← term t)
  | ("Assume", [c]) => return .assume (← constr c)
  | ("Assert", [c]) => return .assert (← cond c)
  -- an error if it can't hold, and else the same
  | ("Must", [c, _]) => return .assert (← cond c)
  | ("Cond", [c, a, b, _]) => return .cond (← cond c) (← listOf stmt a) (← listOf stmt b)
  | ("Raise", []) => return .raise
  | ("Never", [_]) => return .never
  | ("Break", [l]) => return .brk (← listOf str l)
  | ("Continue", [l]) => return .cont (← listOf str l)
  | ("Loop", [c, b]) => return .loop (← listOf (pair str str) c) (← listOf stmt b)
  | ("For", [x, a, b, c, body]) =>
    return .range (← str x) (← term a) (← term b) (← listOf (pair str str) c) (← listOf stmt body)
  | _ => bad "a statement" j

def program (j : Json) : R Prog := do
  let lib (j : Json) : R Lib := do
    let o ← j.getObjVal? "overloads"
    let l ← match o with
      | .arr _ => listOf decl o
      | o => do pure [← decl o]
    return ⟨← str (← j.getObjVal? "name"), l⟩
  let func (j : Json) : R Func := do
    let b ← j.getObjVal? "body"
    let g := match j.getObjVal? "group" with | .ok (.str g) => some g | _ => none
    return ⟨← str (← j.getObjVal? "name"), ← decl (← j.getObjVal? "sig"),
      ← maybe (listOf stmt) b, g⟩
  return ⟨← listOf lib (← j.getObjVal? "env"), ← listOf func (← j.getObjVal? "functions")⟩

/-! ## Hints

They name locals, which `loc` numbers. -/

partial def amount (loc : String → Nat) (j : Json) : R Amount := do
  match j with
  | .num _ => return .lit (← j.getInt?)
  | j => do let (x, k) ← pair str (·.getNat?) j; return .at (loc x) k

partial def change (loc : String → Nat) (j : Json) : R Change := do
  match ← node j with
  | ("keep", []) => return .keep
  | ("int", [a]) => return .int (← amount loc a)
  | ("dims", [l]) => return .dims (← listOf (amount loc) l)
  | ("tuple", [l]) => return .tup (← listOf (change loc) l)
  | _ => bad "a change" j

partial def hint (loc : String → Nat) (j : Json) : R Hint := do
  match ← node j with
  | ("over", [k]) => return .over (← k.getNat?)
  | ("if", [s, a, b]) =>
    return .ite (← s.getBool?) (← listOf (hint loc) a) (← listOf (hint loc) b)
  | ("loop", [p, c, a, b]) =>
    return .loop (← p.getBool?)
      (← listOf (pair (fun x => return loc (← str x))
        (maybe (pair (change loc) (change loc)))) c)
      (← listOf (hint loc) a) (← listOf (hint loc) b)
  | ("dead", []) => return .dead
  | _ => bad "a hint" j

end Read

/-- What the checker says of a function: its error, what it requires of callers
besides what's declared, and hints. -/
structure Claim where
  name : String
  accepted : Bool
  inferred : List Constr
  /-- what its calls assert, which its own callers may rely on -/
  passes : List Constr
  /-- the values of the ints in its return type, in order, where they're known -/
  returns : List (Option Entry)
  /-- what the checker assumed of ints it doesn't model -/
  assumed : List String
  hints : List Json

namespace Read

def claims (j : Json) : R (List Claim) := do
  let one (j : Json) : R Claim := do
    return { name := ← str (← j.getObjVal? "name")
             accepted := ← (← j.getObjVal? "ok").getBool?
             inferred := ← listOf constr (← j.getObjVal? "inferred")
             passes := ← listOf constr (← j.getObjVal? "passes")
             returns := ← listOf (fun j => if j.isNull then pure none else some <$> entry j)
               (← j.getObjVal? "returns")
             assumed := ← listOf str (← j.getObjVal? "assumed")
             hints := ← arr (← j.getObjVal? "steps") }
  listOf one (← j.getObjVal? "derivation")

end Read

end Confirm
