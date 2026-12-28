(* the choices made in checking a body, for a second checker to follow: see
   proofs/README.md. they're noted in the order the body is walked, only when
   on is set, and whatever backtracks puts trace back (see Typing.attempt) *)

(* what a dim grows by in an iteration: a number, or the k-th dim or int of a
   local, as it was before the loop *)
type amount = By of int | At of string * int

type change =
  | Keep
  | Grows of amount (* an int *)
  | Dims of amount list (* an array's dims, or a list's length and dims *)
  | Items of change list

type step =
  | Over of int (* the overload a call takes, from 0 *)
  | If of bool * step list * step list
    (* whether what follows is checked after each branch, whose steps then
       include it, and the branches' steps *)
  | Loop of {
      peeled : bool; (* whether the first iteration is checked by itself *)
      carried : (string * (change * change) option) list;
          (* how each carried local changes in the first iteration, and in the
             others. None if it's only known to be an int *)
      first : step list;
      rest : step list;
    }
  | Dead (* this code can't run *)

let on = ref false
let trace : step list ref = ref []
let note (s : step) : unit = if !on then trace := s :: !trace

(* f's result, and the steps it notes, which aren't kept *)
let record (f : unit -> 'a) : 'a * step list =
  let saved = !trace in
  trace := [];
  match f () with
  | v ->
      let steps = List.rev !trace in
      trace := saved;
      (v, steps)
  | exception e ->
      trace := saved;
      raise e

(* a branch's, where None is one that can't run *)
let branch (f : unit -> 'a option) : 'a option * step list =
  match record f with None, _ -> (None, [ Dead ]) | r -> r

(* the steps of an and, or of an or, given each operand's, and whether it's one
   that's evaluated whatever comes before it. any other only runs if those
   before it don't decide the value, so the rest is in a branch *)
let operands ~(all : bool) (l : (bool * step list) list) : unit =
  let rec go = function
    | [] -> []
    | (_, l) :: rest when List.for_all fst rest -> l
    | (_, l) :: rest ->
        l
        @ [ (if all then If (false, go rest, []) else If (false, [], go rest)) ]
  in
  List.iter note (go l)

(* each checked function's steps, from the last time it was checked *)
let steps : (string, step list) Hashtbl.t = Hashtbl.create 16

let of_function (name : string) (f : unit -> 'a) : 'a =
  let v, l = record f in
  if !on then Hashtbl.replace steps name l;
  v
