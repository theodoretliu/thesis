let ctx = Z3.mk_context []

(* a query that times out is unknown, so it's not proved: slow nonlinear
   goals fail instead of hanging *)
let timeout_ms = 2000

(* how long to try before looking for a counterexample *)
let quick_ms = 150
let solver = Z3.Solver.mk_simple_solver ctx

let set_timeout (ms : int) : unit =
  let p = Z3.Params.mk_params ctx in
  Z3.Params.add_int p (Z3.Symbol.mk_string ctx "timeout") ms;
  Z3.Solver.set_parameters solver p

let most_ms = ref 0

(* give each question at most so long *)
let limit (ms : int) : unit =
  most_ms := ms;
  set_timeout ms

let () = limit timeout_ms

(* f, with each of its questions getting at most so long *)
let within (ms : int) (f : unit -> 'a) : 'a =
  set_timeout (min ms !most_ms);
  Fun.protect ~finally:(fun () -> set_timeout !most_ms) f

(* whether the assertions, and es, can all hold. Z3 may raise when the time is
   up, instead of answering that it's unknown *)
let check (es : Z3.Expr.expr list) : Z3.Solver.status =
  try Z3.Solver.check solver es with Z3.Error _ -> Z3.Solver.UNKNOWN

let made = ref 0 (* the names made so far *)

let mk_string () =
  let res = "var" ^ string_of_int !made in
  incr made;
  res

(* whether a dim's or a list variable's name was made after the first n *)
let made_after (n : int) (name : string) : bool =
  let after prefix s =
    let k = String.length prefix in
    if String.starts_with ~prefix s then String.sub s k (String.length s - k)
    else s
  in
  match int_of_string_opt (after "var" (after "list" name)) with
  | Some i -> i >= n
  | None -> false

let mk_int = Z3.Arithmetic.Integer.mk_const_s ctx
let mk_int_numeral = Z3.Arithmetic.Integer.mk_numeral_i ctx

(* the solver's assertions, by a number that identifies them: adding one gives
   a new state, and popping goes back to an earlier one. everything that
   changes the assertions must go through these *)
let state = ref 0
let last_state = ref 0

(* the pairs of sizes that the layers so far needed to be equal. what runs after
   them only runs if they are, so always_differ may use that *)
let needed : (Z3.Expr.expr * Z3.Expr.expr) list ref = ref []
let scopes : (int * (Z3.Expr.expr * Z3.Expr.expr) list) list ref = ref []

let add (es : Z3.Expr.expr list) : unit =
  incr last_state;
  state := !last_state;
  Z3.Solver.add solver es

let push () : unit =
  scopes := (!state, !needed) :: !scopes;
  Z3.Solver.push solver

let rec pop (n : int) : unit =
  match !scopes with
  | (s, pairs) :: rest when n > 0 ->
      scopes := rest;
      needed := pairs;
      state := s;
      Z3.Solver.pop solver 1;
      pop (n - 1)
  | _ -> ()

(* remember f's answers about a term in each state. checking a body asks the
   same things many times, for error messages and when it tries an overload or
   a statement again. the term is kept so that its id stays its own *)
let remember (f : Z3.Expr.expr -> 'a) : Z3.Expr.expr -> 'a =
  let answers : (int * int, Z3.Expr.expr * 'a) Hashtbl.t =
    Hashtbl.create 1024
  in
  fun e ->
    let key = (!state, Z3.AST.get_id (Z3.Expr.ast_of_expr e)) in
    match Hashtbl.find_opt answers key with
    | Some (_, answer) -> answer
    | None ->
        let answer = f e in
        Hashtbl.replace answers key (e, answer);
        answer

(* an assignment that satisfies the assertions, if the solver finds one *)
let model : unit -> Z3.Model.model option =
  let latest = ref None in
  fun () ->
    match !latest with
    | Some (s, m) when s = !state -> m
    | _ ->
        let m =
          match check [] with
          | Z3.Solver.SATISFIABLE -> Z3.Solver.get_model solver
          | _ -> None
        in
        latest := Some (!state, m);
        m

(* what the dims and ints computed from others were defined as. names are
   never reused, so a definition holds wherever its name is in scope *)
let definitions : (string, Z3.Expr.expr) Hashtbl.t = Hashtbl.create 16

(* the dims whose definitions were found with what's assumed of others, like the
   -1 in x.view(b, -1) where x is [b, 8, h, w] and h and w are 32 here. it isn't
   8 * 32 * 32 by definition, so written_out leaves them as they are *)
let relative : (string, unit) Hashtbl.t = Hashtbl.create 16

(* e over dims and ints that weren't computed from others, in Z3's normal form:
   what's computed the same way from the same dims is written the same way *)
let full_definitions : (string, Z3.Expr.expr) Hashtbl.t = Hashtbl.create 64

let written_out (e : Z3.Expr.expr) : Z3.Expr.expr =
  let rec defined e =
    if Z3.Expr.is_const e then
      let name = Z3.Expr.to_string e in
      match Hashtbl.find_opt full_definitions name with
      | Some e' -> e'
      | None when Hashtbl.mem relative name -> e
      | None -> (
          match Hashtbl.find_opt definitions name with
          | None -> e
          | Some e' ->
              let e' = defined e' in
              Hashtbl.replace full_definitions name e';
              e')
    else
      match Z3.Expr.get_args e with
      | [] -> e
      | args -> Z3.Expr.update e (List.map defined args)
  in
  Z3.Expr.simplify (defined e) None

(* written_out, and multiplied out, so that terms that cancel are gone *)
let multiplied_out : Z3.Expr.expr -> Z3.Expr.expr =
  let p = Z3.Params.mk_params ctx in
  Z3.Params.add_bool p (Z3.Symbol.mk_string ctx "som") true;
  fun e -> Z3.Expr.simplify (written_out e) (Some p)

(* whether two sizes differ whatever the unknowns in them are, like 2 * h and h.
   only how they're computed counts, with what the layers before needed, and not
   what's assumed here. both are at
   least 1: networks aren't written for empty arrays. with ~ones:false, one that
   can be 1 isn't told apart from the other, as in broadcasting *)
let always_differ : ones:bool -> Z3.Expr.expr -> Z3.Expr.expr -> bool =
  let solver = Z3.Solver.mk_simple_solver ctx in
  let p = Z3.Params.mk_params ctx in
  Z3.Params.add_int p (Z3.Symbol.mk_string ctx "timeout") 100;
  Z3.Solver.set_parameters solver p;
  let answers = Hashtbl.create 16 in
  fun ~ones a b ->
    let a = written_out a and b = written_out b in
    let facts =
      List.map
        (fun (a, b) -> Z3.Boolean.mk_eq ctx (written_out a) (written_out b))
        !needed
    in
    let text = List.map Z3.Expr.to_string (a :: b :: facts) in
    let key = (ones, text) in
    match Hashtbl.find_opt answers key with
    | Some answer -> answer
    | None ->
        let one = mk_int_numeral 1 in
        let is_one e = Z3.Boolean.mk_eq ctx e one in
        let same = Z3.Boolean.mk_eq ctx a b in
        let fits =
          if ones then same
          else Z3.Boolean.mk_or ctx [ same; is_one a; is_one b ]
        in
        let positive e = Z3.Arithmetic.mk_ge ctx e one in
        let answer =
          try
            Z3.Solver.check solver ([ positive a; positive b; fits ] @ facts)
            = Z3.Solver.UNSATISFIABLE
          with Z3.Error _ -> false
        in
        Hashtbl.replace answers key answer;
        answer

(* the unknowns that a term is about, seeing through definitions *)
let unknowns (e : Z3.Expr.expr) : Z3.Expr.expr list =
  let seen = Hashtbl.create 16 in
  let rec go acc e =
    let id = Z3.AST.get_id (Z3.Expr.ast_of_expr e) in
    if Hashtbl.mem seen id then acc
    else (
      Hashtbl.add seen id ();
      if not (Z3.Expr.is_const e) then
        List.fold_left go acc (Z3.Expr.get_args e)
      else if Z3.Arithmetic.is_int_numeral e || not (Z3.Arithmetic.is_int e)
      then acc
      else
        let name = Z3.Expr.to_string e in
        match Hashtbl.find_opt definitions name with
        | Some e' when not (Hashtbl.mem relative name) -> go acc e'
        | _ -> e :: acc)
  in
  List.rev (go [] e)

(* whether f is false for some small sizes. the solver can take long to find
   any if f is about products and quotients, and with numbers it's quick *)
let refuted_by_numbers (f : Z3.Expr.expr) : bool =
  let xs = unknowns f in
  let r = Random.State.make [| 7 |] in
  let sizes = [| 1; 2; 2; 3; 4; 5; 6; 8 |] in
  let numbers () =
    List.map
      (fun x ->
        Z3.Boolean.mk_eq ctx x
          (mk_int_numeral sizes.(Random.State.int r (Array.length sizes))))
      xs
  in
  let rec go n =
    n > 0
    && (check (Z3.Boolean.mk_not ctx f :: numbers ()) = Z3.Solver.SATISFIABLE
       || go (n - 1))
  in
  go 12

let prove : Z3.Expr.expr -> bool =
  remember (fun f ->
      (* a counterexample at hand is quicker than asking for one *)
      let refuted =
        match Option.bind (model ()) (fun m -> Z3.Model.eval m f true) with
        | Some v -> Z3.Boolean.is_false v
        | None -> false
      in
      (not refuted)
      &&
      (* most questions are quick. a hard one may be false *)
      match within quick_ms (fun () -> check [ Z3.Boolean.mk_not ctx f ]) with
      | Z3.Solver.UNSATISFIABLE -> true
      | Z3.Solver.SATISFIABLE -> false
      | Z3.Solver.UNKNOWN ->
          (not (within quick_ms (fun () -> refuted_by_numbers f)))
          && check [ Z3.Boolean.mk_not ctx f ] = Z3.Solver.UNSATISFIABLE)

(* whether f is plain to see. it isn't remembered: prove may know better *)
let at_once (f : Z3.Expr.expr) : bool =
  let e = written_out f in
  Z3.Boolean.is_true e
  || (not (Z3.Boolean.is_false e))
     && within 20 (fun () -> check [ Z3.Boolean.mk_not ctx f ])
        = Z3.Solver.UNSATISFIABLE

let mk_int_var i =
  let var_name = mk_string () in
  let int_num = mk_int_numeral i in
  let var_expr = mk_int var_name in
  let equality = Z3.Boolean.mk_eq ctx int_num var_expr in
  add [ equality ];
  var_name

let prove_int_eq i1 i2 = prove (Z3.Boolean.mk_eq ctx i1 i2)
let add_int (xs : string list) = Z3.Arithmetic.mk_add ctx (List.map mk_int xs)
let mul_int (xs : string list) = Z3.Arithmetic.mk_mul ctx (List.map mk_int xs)

(* dimensions are natural numbers *)
let assume_dim (name : string) =
  add [ Z3.Arithmetic.mk_ge ctx (mk_int name) (mk_int_numeral 0) ]

(* user-facing names of dimensions, e.g. d for a parameter's dim *)
let dim_labels : (string, string Lazy.t) Hashtbl.t = Hashtbl.create 16

(* name a dim for messages. every computed one gets a name, few are ever shown,
   and it can take the solver long to find that one is a number *)
let label_dim (name : string) (label : string Lazy.t) : unit =
  Hashtbl.replace dim_labels name label

let dim_label (name : string) : string option =
  Option.bind (Hashtbl.find_opt dim_labels name) (fun label ->
      match Lazy.force label with
      | l -> Some l
      (* two that are named after each other *)
      | exception CamlinternalLazy.Undefined -> None)

let fresh_dim ?(label = "") () =
  let name = mk_string () in
  assume_dim name;
  if label <> "" then label_dim name (lazy label);
  name

let define (name : string) (e : Z3.Expr.expr) : unit =
  Hashtbl.replace definitions name e;
  add [ Z3.Boolean.mk_eq ctx (mk_int name) e ]

(* what a dim that was made before, like the one for a -1, turns out to be; and
   forget that, if it was in an attempt that failed *)
let define_dim (name : string) (e : Z3.Expr.expr) : unit =
  define name e;
  Hashtbl.reset full_definitions

let undefine_dim (name : string) : unit =
  if Hashtbl.mem definitions name then (
    Hashtbl.remove definitions name;
    Hashtbl.reset full_definitions)

let add_to_solver (e : Z3.Expr.expr) =
  (* a copy of a labeled dimension keeps its label *)
  let label =
    if Z3.Expr.is_const e then Hashtbl.find_opt dim_labels (Z3.Expr.to_string e)
    else None
  in
  let new_var_name = fresh_dim () in
  Option.iter (label_dim new_var_name) label;
  define new_var_name e;
  new_var_name

(* k times others. k was computed from the values of numbers, which may be what's
   assumed here of sizes that aren't known: then it's relative (see above) *)
let times_number (k : int) ~(numbers : Z3.Expr.expr list)
    (others : Z3.Expr.expr list) : Z3.Expr.expr list =
  let known e = Z3.Arithmetic.is_int_numeral (written_out e) in
  if List.for_all known numbers then
    if k = 1 then others else mk_int_numeral k :: others
  else
    let name = mk_string () in
    Hashtbl.replace relative name ();
    define name (mk_int_numeral k);
    mk_int name :: others

(* a name for what may turn out to be a dim, e.g. a loop's guess at one.
   nothing has that size yet, so it isn't known to be natural *)
let possible_dim (e : Z3.Expr.expr) : string =
  let name = mk_string () in
  define name e;
  name

(* the unique integer value the solver's assertions force e to take, if any *)
let determined_int : Z3.Expr.expr -> int option =
  remember (fun e ->
      match Option.bind (model ()) (fun m -> Z3.Model.eval m e true) with
      | Some value
        when Z3.Arithmetic.is_int_numeral value
             && prove (Z3.Boolean.mk_eq ctx e value) ->
          int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string value)
      | _ -> None)

(* list variables: a symbolic, unknown-length run of dimensions inside an
   argument's shape, like *B in the body of def f(x: [*B, d]). they share the
   namespace of dimension names; label is the user-facing name *)
let list_vars : (string, string) Hashtbl.t = Hashtbl.create 16
let is_list_var (name : string) = Hashtbl.mem list_vars name
let list_label (name : string) = Hashtbl.find list_vars name

(* a list variable standing for a parameter's *#A inside a body: some shape
   that broadcasts to A's dims, which is all that's known about it *)
let broadcast_targets : (string, string list) Hashtbl.t = Hashtbl.create 16

(* the product and number of a list variable's dimensions *)
let prod_of_list (name : string) = mk_int ("prod_" ^ name)
let rank_of_list (name : string) = mk_int ("rank_" ^ name)

let fresh_list ?(label = "") () =
  let name = "list" ^ mk_string () in
  Hashtbl.add list_vars name (if label = "" then name else label);
  let zero = mk_int_numeral 0 in
  add
    [
      Z3.Arithmetic.mk_ge ctx (prod_of_list name) zero;
      Z3.Arithmetic.mk_ge ctx (rank_of_list name) zero;
      (* the empty list's product is 1 *)
      Z3.Boolean.mk_implies ctx
        (Z3.Boolean.mk_eq ctx (rank_of_list name) zero)
        (Z3.Boolean.mk_eq ctx (prod_of_list name) (mk_int_numeral 1));
    ];
  name

module StringMap = Map.Make (String)

(* unfoldings of list variables the solver proved nonempty: B = [*B', b] or
   B = [b, *B']. each defines fresh variables from B, so recording one assumes
   nothing about B. unfolded variables are replaced everywhere by [expand] *)
let unfoldings : string list StringMap.t ref = ref StringMap.empty

(* how many unfoldings produced a list variable; bounds the search *)
let unfold_depth : (string, int) Hashtbl.t = Hashtbl.create 16
let max_unfold_depth = 8

let can_unfold (name : string) =
  is_list_var name
  && (not (StringMap.mem name !unfoldings))
  && Option.value ~default:0 (Hashtbl.find_opt unfold_depth name)
     < max_unfold_depth
  && prove (Z3.Arithmetic.mk_ge ctx (rank_of_list name) (mk_int_numeral 1))

let unfold ~(right : bool) (name : string) : unit =
  let label = list_label name in
  let rest = fresh_list ~label:(label ^ if right then "[:-1]" else "[1:]") () in
  let dim = fresh_dim ~label:(label ^ if right then "[-1]" else "[0]") () in
  Hashtbl.replace unfold_depth rest
    (1 + Option.value ~default:0 (Hashtbl.find_opt unfold_depth name));
  add
    [
      Z3.Boolean.mk_eq ctx (rank_of_list name)
        (Z3.Arithmetic.mk_add ctx [ rank_of_list rest; mk_int_numeral 1 ]);
      Z3.Boolean.mk_eq ctx (prod_of_list name)
        (Z3.Arithmetic.mk_mul ctx [ prod_of_list rest; mk_int dim ]);
    ];
  unfoldings :=
    StringMap.add name
      (if right then [ rest; dim ] else [ dim; rest ])
      !unfoldings

(* rewrite unfolded list variables into their parts, and drop list variables
   provably empty *)
let rec expand (l : string list) : string list =
  List.concat_map
    (fun x ->
      if not (is_list_var x) then [ x ]
      else
        match StringMap.find_opt x !unfoldings with
        | Some parts -> expand parts
        | None ->
            if prove (Z3.Boolean.mk_eq ctx (rank_of_list x) (mk_int_numeral 0))
            then []
            else [ x ])
    l

(* run f with its own solver assertions and unfoldings, e.g. a function's
   requires while checking its body. f may leave scopes of its own pushed *)
let scoped (f : unit -> 'a) : 'a =
  let saved = !unfoldings and level = Z3.Solver.get_num_scopes solver in
  push ();
  Fun.protect
    ~finally:(fun () ->
      pop (Z3.Solver.get_num_scopes solver - level);
      unfoldings := saved)
    f
