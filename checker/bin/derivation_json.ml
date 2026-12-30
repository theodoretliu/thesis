(* a derivation as JSON, for the checker in proofs/ (Confirm/IR.lean reads it):
   for each function, what it requires of callers besides what's declared, what
   its calls assert, the values of the ints it returns, and the choices made in
   checking its body *)

open Numpy_checking
open Numpy_checking.Typing

let node name l = `List (`String name :: l)
let int i = `Int i
let string s = `String s

(* constraints, as Ir_json reads them. inferred ones only have ints *)
let rec entry = function
  | Id x -> node "Id" [ string x ]
  | Int i -> node "Int" [ int i ]
  | Add (a, b) -> node "Add" [ entry a; entry b ]
  | Sub (a, b) -> node "Sub" [ entry a; entry b ]
  | Mul (a, b) -> node "Mul" [ entry a; entry b ]
  | Div (a, b) -> node "Div" [ entry a; entry b ]
  | Min (a, b) -> node "Min" [ entry a; entry b ]
  | Max (a, b) -> node "Max" [ entry a; entry b ]
  | Prod a -> node "Prod" [ string a ]
  | Rank a -> node "Rank" [ string a ]
  | Index (a, i) ->
      let i = match i with Left x -> string x | Right i -> int i in
      node "Index" [ string a; i ]
  | e -> node "Other" [ string (string_of_entry e) ]

let rec constr = function
  | Eq (a, b) -> node "Eq" [ entry a; entry b ]
  | Le (a, b) -> node "Le" [ entry a; entry b ]
  | Lt (a, b) -> node "Lt" [ entry a; entry b ]
  | When (c, c') -> node "When" [ constr c; constr c' ]
  | BroadcastsTo (a, b) -> node "BroadcastsTo" [ string a; string b ]

let amount : Derivation.amount -> _ = function
  | By k -> int k
  | At (x, k) -> `List [ string x; int k ]

let rec change : Derivation.change -> _ = function
  | Keep -> node "keep" []
  | Grows a -> node "int" [ amount a ]
  | Dims l -> node "dims" [ `List (List.map amount l) ]
  | Items l -> node "tuple" [ `List (List.map change l) ]

let rec step : Derivation.step -> _ = function
  | Over k -> node "over" [ int k ]
  | If (split, a, b) -> node "if" [ `Bool split; steps a; steps b ]
  | Dead -> node "dead" []
  | Loop { peeled; carried; first; rest } ->
      let local (x, c) =
        let c =
          match c with
          | None -> `Null
          | Some (first, rest) -> `List [ change first; change rest ]
        in
        `List [ string x; c ]
      in
      node "loop"
        [
          `Bool peeled; `List (List.map local carried); steps first; steps rest;
        ]

and steps l = `List (List.map step l)

let claim (name : string) ~(ok : bool) (inferred : constr list)
    (passes : constr list) (returns : entry option list) (assumed : string list)
    =
  let l = Option.value ~default:[] (Hashtbl.find_opt Derivation.steps name) in
  `Assoc
    [
      ("name", string name);
      ("ok", `Bool ok);
      ("inferred", `List (List.map constr inferred));
      ("passes", `List (List.map constr passes));
      ("returns", `List (List.map (Option.fold ~none:`Null ~some:entry) returns));
      ("assumed", `List (List.map string assumed));
      ("steps", steps l);
    ]
