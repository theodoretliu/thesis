open Z3utils

type ('a, 'b) either = Left of 'a | Right of 'b [@@deriving show]

type entry =
  | Id of string
  | Add of entry * entry
  | Sub of entry * entry
  | Mul of entry * entry
  | Div of entry * entry (* floor division; divisor must be provably positive *)
  | Min of entry * entry
  | Max of entry * entry
  | Spread of string
  | Drop of string * (string, int) either list
  | Keep of string * (string, int) either list
  | Int of int
  | Broadcast of string
    (* jaxtyping's *#A: a run of dims that broadcasts to the bound spread A *)
  | BroadcastDim of string (* jaxtyping's #q: one dim equal to q or 1 *)
  | Broadcasted of string list
    (* the broadcast of already-bound spreads, e.g. the result of x + y *)
  | Permute of string * (string, int) either list (* result[i] = A[p[i]] *)
  | Swap of string * (string, int) either * (string, int) either
    (* exchange two dims, e.g. transpose(1, 2) *)
  | SetAt of string * (string, int) either list * entry
    (* replace dims at indices, e.g. keepdim=True *)
  | InsertAt of string * (string, int) either * entry
    (* insert a dim, e.g. unsqueeze *)
  | Prod of string (* product of a bound spread's dims, e.g. flatten *)
  | Rank of string (* number of dims in a bound spread *)
  | Index of string * (string, int) either
    (* one dim of a bound spread, e.g. x.size(i) *)
[@@deriving show]

type typ =
  | Nparray of entry list
  | TypeShape of entry list (* a tuple of ints used as a shape, like x.shape *)
  | TypeInt
  | IntExpr of entry (* an int whose value is the given dimension expression *)
  | TypeLiteralInt of int (* python Literal[i]; bools are 0 and 1 *)
  | TypeTuple of typ list (* only as a return type *)
  | TypeOptional of typ
    (* only in a return type: None or the type, e.g. a loss that's only
       computed when targets are given *)
[@@deriving show]

type funtyp = (string * typ) list * typ

(* relations between arithmetic dimensions *)
type constr =
  | Eq of entry * entry
  | Le of entry * entry
  | Lt of entry * entry
  | BroadcastsTo of string * string
    (* spread A broadcasts to spread B: x.expand( *B) for x: [*A] *)
  | When of constr * constr
    (* the second holds if the first does: only one case of a function
       asserts it *)
[@@deriving show]

(* a function type with refinements:
   - requires: must be provable from the arguments (preconditions)
   - inferred: requires inferred from the body. callers may infer them in
     turn, including relations, e.g. t <= block_size, which a declared
     requires only allows for sign facts
   - exists: fresh dimensions the result may use (data-dependent shapes)
   - ensures: assumed about the exists dims afterwards (postconditions)
   - passes: ensures inferred from the body: what the functions it calls
     assert, which holds whenever it returns
   - invariant: holds for the int arguments whenever the function can be
     called, so the body and its callers both assume it. a method's int
     parameters are its instance's constructor ints, and its invariant is
     the constructor's requires and ensures: every instance was built
     satisfying them *)
type signature = {
  params : (string * typ) list;
  ret : typ;
  requires : constr list;
  inferred : constr list;
  exists : string list;
  ensures : constr list;
  passes : constr list;
  invariant : constr list;
}

type arg =
  | Dimensions of string list
  | Sizes of string list (* a shape itself, x.shape, rather than an array *)
  | LiteralInt of int
  | Int (* an int with no known value or identity *)
  | SymInt of string (* an int whose value is the named z3 variable *)
  | Tuple of arg list
  | Arrays of string list option
    (* a list of arrays of one shape, as the dims they'd have stacked: their
       number, and then theirs. None is an empty list, whose arrays' shape
       isn't known yet. a list changes where it's appended to, so it can't be
       given a second name: see Append *)
  | Maybe of arg
    (* an Optional result: None or the value. only unpacking or returning it
       is supported, since which one isn't known *)
[@@deriving show]

exception TypeError of string
exception KindError of string

(* readable forms of shapes for diagnostics *)
let rec string_of_entry (e : entry) : string =
  let idx = function Left s -> s | Right i -> string_of_int i in
  let idxs l = String.concat ", " (List.map idx l) in
  let arith = function
    | (Add _ | Sub _ | Mul _ | Div _) as e -> "(" ^ string_of_entry e ^ ")"
    | e -> string_of_entry e
  in
  match e with
  | Id x -> x
  | Int i -> string_of_int i
  | Add (a, b) -> arith a ^ " + " ^ arith b
  | Sub (a, b) -> arith a ^ " - " ^ arith b
  | Mul (a, b) -> arith a ^ " * " ^ arith b
  | Div (a, b) -> arith a ^ " // " ^ arith b
  | Min (a, b) -> "min(" ^ string_of_entry a ^ ", " ^ string_of_entry b ^ ")"
  | Max (a, b) -> "max(" ^ string_of_entry a ^ ", " ^ string_of_entry b ^ ")"
  | Spread a -> "*" ^ a
  | Drop (a, l) -> "Drop(" ^ a ^ ", [" ^ idxs l ^ "])"
  | Keep (a, l) -> "Keep(" ^ a ^ ", [" ^ idxs l ^ "])"
  | Broadcast a -> "*#" ^ a
  | BroadcastDim x -> "#" ^ x
  | Broadcasted l -> "Broadcasted(" ^ String.concat ", " l ^ ")"
  | Permute (a, l) -> "Permute(" ^ a ^ ", [" ^ idxs l ^ "])"
  | Swap (a, i, j) -> "Swap(" ^ a ^ ", " ^ idx i ^ ", " ^ idx j ^ ")"
  | SetAt (a, l, d) ->
      "SetAt(" ^ a ^ ", [" ^ idxs l ^ "], " ^ string_of_entry d ^ ")"
  | InsertAt (a, i, d) ->
      "InsertAt(" ^ a ^ ", " ^ idx i ^ ", " ^ string_of_entry d ^ ")"
  | Prod a -> "prod(" ^ a ^ ")"
  | Rank a -> "rank(" ^ a ^ ")"
  | Index (a, i) -> a ^ "[" ^ idx i ^ "]"

(* a solver term as infix arithmetic, with determined parts as numbers and
   dimensions by their labels *)
let rec string_of_expr (e : Z3.Expr.expr) : string =
  match Z3utils.determined_int e with
  | Some i -> string_of_int i
  | None -> (
      let args = Z3.Expr.get_args e in
      (* a dim labeled by an expression, like d + 1, is one operand too *)
      let operand a =
        let s = string_of_expr a in
        if
          (Z3.Expr.get_num_args a = 0 && not (String.contains s ' '))
          || Z3utils.determined_int a <> None
        then s
        else "(" ^ s ^ ")"
      in
      let infix op = String.concat (" " ^ op ^ " ") (List.map operand args) in
      match Z3.FuncDecl.get_decl_kind (Z3.Expr.get_func_decl e) with
      | _ when Z3.Expr.is_const e -> (
          match Z3utils.dim_label (Z3.Expr.to_string e) with
          | Some label -> label
          | None -> Z3.Expr.to_string e)
      | Z3enums.OP_ADD -> infix "+"
      | Z3enums.OP_SUB -> infix "-"
      | Z3enums.OP_MUL -> (
          let one a = Z3utils.determined_int a = Some 1 in
          match List.filter (fun a -> not (one a)) args with
          | [] -> "1"
          | [ a ] -> string_of_expr a
          | args -> String.concat " * " (List.map operand args))
      | Z3enums.OP_IDIV -> infix "//"
      | Z3enums.OP_UMINUS -> "-" ^ operand (List.hd args)
      | Z3enums.OP_LE -> infix "<="
      | Z3enums.OP_LT -> infix "<"
      | Z3enums.OP_GE -> infix ">="
      | Z3enums.OP_GT -> infix ">"
      | Z3enums.OP_EQ -> infix "=="
      | Z3enums.OP_ITE -> (
          match args with
          | [ c; a; b ] -> (
              let min_max =
                match Z3.Expr.get_args c with
                | [ x; y ] when Z3.Arithmetic.is_le c ->
                    if Z3.Expr.equal x a && Z3.Expr.equal y b then Some "min"
                    else if Z3.Expr.equal x b && Z3.Expr.equal y a then
                      Some "max"
                    else None
                | _ -> None
              in
              match min_max with
              | Some f ->
                  f ^ "(" ^ string_of_expr a ^ ", " ^ string_of_expr b ^ ")"
              | None ->
                  string_of_expr a ^ " if " ^ string_of_expr c ^ " else "
                  ^ string_of_expr b)
          | _ -> Z3.Expr.to_string e)
      | _ -> Z3.Expr.to_string e)

let string_of_dim (v : string) : string =
  if Z3utils.is_list_var v then "*" ^ Z3utils.list_label v
  else string_of_expr (Z3utils.mk_int v)

(* "name = value", or just the name when the value is only its label *)
let with_value (name : string) (e : Z3.Expr.expr) : string =
  let v = string_of_expr e in
  if v = name then name else name ^ " = " ^ v

let string_of_dims l =
  "[" ^ String.concat ", " (List.map string_of_dim (Z3utils.expand l)) ^ "]"

let rec string_of_typ = function
  | TypeShape l ->
      "shape (" ^ String.concat ", " (List.map string_of_entry l) ^ ")"
  | Nparray l ->
      "array[" ^ String.concat ", " (List.map string_of_entry l) ^ "]"
  | TypeInt -> "int"
  | TypeLiteralInt i -> "Literal[" ^ string_of_int i ^ "]"
  | IntExpr e -> "int{" ^ string_of_entry e ^ "}"
  | TypeTuple [] -> "None"
  | TypeTuple ts ->
      "tuple[" ^ String.concat ", " (List.map string_of_typ ts) ^ "]"
  | TypeOptional t -> "Optional[" ^ string_of_typ t ^ "]"

let rec string_of_arg = function
  | Sizes l -> "shape " ^ string_of_dims l
  | Dimensions l -> "array of shape " ^ string_of_dims l
  | LiteralInt i -> "Literal[" ^ string_of_int i ^ "]"
  | Int -> "int"
  | SymInt v -> "int " ^ string_of_dim v
  | Tuple [] -> "None"
  | Tuple l -> "tuple (" ^ String.concat ", " (List.map string_of_arg l) ^ ")"
  | Maybe v -> "None or " ^ string_of_arg v
  | Arrays None -> "an empty list"
  | Arrays (Some []) -> assert false
  | Arrays (Some (n :: l)) ->
      "a list of " ^ string_of_dim n ^ " arrays of shape " ^ string_of_dims l

module StringMap = Map.Make (struct
  type t = string

  let compare = compare
end)

module StringSet = Set.Make (struct
  type t = string

  let compare = compare
end)

(* single dimension variables, spread variables, named parameters *)
type mapping_type =
  Z3.Expr.expr StringMap.t * string list StringMap.t * arg StringMap.t

let is_int_param (x : string) (param_var_mapping : typ StringMap.t) : bool =
  match StringMap.find_opt x param_var_mapping with
  | Some TypeInt
  | Some (Nparray [])
  | Some (IntExpr _)
  | Some (TypeLiteralInt _) ->
      true
  | _ -> false

(* arithmetic dimensions may only mention already-bound dimension variables,
   integer parameters, and integer literals *)
let rec check_arith_signature
    ((vars, _spread_vars, param_var_mapping) :
      StringSet.t * StringSet.t * typ StringMap.t) (e : entry) : unit =
  match e with
  | Id x ->
      if not (StringSet.mem x vars || is_int_param x param_var_mapping) then
        raise (KindError ("Unbound variable " ^ x ^ " in arithmetic dimension"))
  | Int _ -> ()
  | Prod a | Rank a ->
      if not (StringSet.mem a _spread_vars) then
        raise
          (KindError (string_of_entry e ^ " needs an already-bound spread var"))
  | Index (a, i) ->
      if not (StringSet.mem a _spread_vars) then
        raise
          (KindError (string_of_entry e ^ " needs an already-bound spread var"));
      begin match i with
      | Left s when not (is_int_param s param_var_mapping) ->
          raise (KindError ("Index to " ^ string_of_entry e ^ " is not an int"))
      | _ -> ()
      end
  | Add (e1, e2)
  | Sub (e1, e2)
  | Mul (e1, e2)
  | Div (e1, e2)
  | Min (e1, e2)
  | Max (e1, e2) ->
      check_arith_signature (vars, _spread_vars, param_var_mapping) e1;
      check_arith_signature (vars, _spread_vars, param_var_mapping) e2
  | Spread _ | Drop _ | Keep _ | Broadcast _ | Broadcasted _ | Permute _
  | Swap _ | SetAt _ | InsertAt _ ->
      raise
        (KindError ("List dimension inside arithmetic: " ^ string_of_entry e))
  | BroadcastDim _ ->
      raise
        (KindError ("Broadcastable dim inside arithmetic: " ^ string_of_entry e))

(* given a set of already declared variables and spread variables, this
function checks that the entry type is well-kinded. particularly, it ensures
a few things:
   - new variables are not introduced under arithmetic
   - introduction of new variables do not shadow spread variables and vice versa
   - Spread, Drop, Keep and Broadcast do not occur under arithmetic
   - Id may reference an integer parameter (thesis rule CheckDimIdFoundInParams)
   - Drop needs a spread variable as its first argument and only vars mapping to TypeInts as its second *)
let rec check_entry_signature
    ((vars, spread_vars, param_var_mapping) as orig :
      StringSet.t * StringSet.t * typ StringMap.t) (e : entry)
    (can_intro : bool) : StringSet.t * StringSet.t * typ StringMap.t =
  match e with
  | Id x when is_int_param x param_var_mapping -> orig
  | Id x ->
      if can_intro then
        if StringSet.mem x spread_vars || StringMap.mem x param_var_mapping then
          raise
            (KindError
               "Attempt to intro variable which is already spread or parameter \
                variable")
        else (StringSet.add x vars, spread_vars, param_var_mapping)
      else if StringSet.mem x vars then (vars, spread_vars, param_var_mapping)
      else raise (KindError "Attempt to intro new variable in bad context")
  | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _ | Rank _ | Index _ ->
      check_arith_signature orig e;
      orig
  | Spread x ->
      if can_intro then
        if StringSet.mem x vars || StringMap.mem x param_var_mapping then
          raise
            (KindError
               "Attempt to intro spread variable which is already variable")
        else (vars, StringSet.add x spread_vars, param_var_mapping)
      else if StringSet.mem x spread_vars then
        (vars, spread_vars, param_var_mapping)
      else raise (KindError "Attempt to intro new variable in bad context")
  | BroadcastDim x ->
      (* like a dim, it binds x where it first appears. only a parameter's
         shape may say that a dim broadcasts *)
      if not can_intro then
        raise
          (KindError
             ("A broadcastable dim " ^ string_of_entry e
            ^ " can only be in a parameter's shape"))
      else check_entry_signature orig (Id x) true
  | Drop _ | Keep _ | Permute _ | Swap _ | SetAt _ | InsertAt _ -> (
      (* list functions of a bound spread, indexed by literals or int params *)
      let arr, indices, inserted =
        match e with
        | Drop (arr, indices) | Keep (arr, indices) | Permute (arr, indices) ->
            (arr, indices, None)
        | Swap (arr, i, j) -> (arr, [ i; j ], None)
        | SetAt (arr, indices, d) -> (arr, indices, Some d)
        | InsertAt (arr, index, d) -> (arr, [ index ], Some d)
        | _ -> failwith "impossible"
      in
      if not (StringSet.mem arr spread_vars) then
        raise
          (KindError
             ("First argument to " ^ string_of_entry e ^ " is not a spread var"))
      else if
        List.exists
          (fun index ->
            match index with
            | Left s -> not (is_int_param s param_var_mapping)
            | Right _ -> false)
          indices
      then
        raise
          (KindError ("Indices to " ^ string_of_entry e ^ " are not integers"))
      else
        match inserted with
        | Some (Id x)
          when can_intro
               && not
                    (StringSet.mem x vars
                    || StringSet.mem x spread_vars
                    || StringMap.mem x param_var_mapping) ->
            (* in a parameter's shape, a new dim is bound to the one there:
               cat's second array is SetAt(A, [dim], n) for some n *)
            (StringSet.add x vars, spread_vars, param_var_mapping)
        | _ ->
            Option.iter (check_arith_signature orig) inserted;
            orig)
  | Int i ->
      if i < 0 then raise (KindError "Negative dimension literal") else orig
  | Broadcast s ->
      if not (StringSet.mem s spread_vars) then
        raise (KindError "Argument to broadcast is not already a spread var")
      else orig
  | Broadcasted names ->
      if
        names = []
        || not (List.for_all (fun s -> StringSet.mem s spread_vars) names)
      then raise (KindError "Broadcasted needs already-bound spread vars")
      else orig

let is_int_typed ((_, t) : string * typ) : bool =
  match t with TypeInt | TypeLiteralInt _ -> true | _ -> false

(* int parameters come first, so a shape may name one declared after it *)
let ints_first (params : (string * typ) list) : (string * typ) list =
  let ints, rest = List.partition is_int_typed params in
  ints @ rest

let check_args_signature (funargtyps : (string * typ) list) :
    StringSet.t * StringSet.t * typ StringMap.t =
  let check_args_signature'
      ((vars, spread_vars, param_var_mapping) :
        StringSet.t * StringSet.t * typ StringMap.t)
      ((param_name, arg) : string * typ) :
      StringSet.t * StringSet.t * typ StringMap.t =
    (* don't allow parameter names to be in the set of already used variables *)
    if
      List.exists (StringSet.mem param_name) [ vars; spread_vars ]
      || StringMap.mem param_name param_var_mapping
    then raise (KindError "Parameter name already used")
    else
      let new_param_var_mapping =
        StringMap.add param_name arg param_var_mapping
      in

      match arg with
      | TypeInt | TypeLiteralInt _ -> (vars, spread_vars, new_param_var_mapping)
      | TypeTuple _ -> raise (KindError "Tuple parameters aren't supported")
      | TypeOptional _ ->
          raise (KindError "Optional is only supported in a return type")
      | IntExpr e ->
          (* e may only mention what earlier parameters bound *)
          check_arith_signature (vars, spread_vars, param_var_mapping) e;
          (vars, spread_vars, new_param_var_mapping)
      | Nparray l | TypeShape l ->
          let new_vars, new_spread_vars, new_param_var_mapping =
            List.fold_left
              (fun acc e -> check_entry_signature acc e true)
              (vars, spread_vars, new_param_var_mapping)
              l
          in
          (new_vars, new_spread_vars, new_param_var_mapping)
  in

  List.fold_left check_args_signature'
    (StringSet.empty, StringSet.empty, StringMap.empty)
    (ints_first funargtyps)

let rec check_constr_signature ctx (c : constr) : unit =
  match c with
  | When (c, c') ->
      check_constr_signature ctx c;
      check_constr_signature ctx c'
  | Eq (e1, e2) | Le (e1, e2) | Lt (e1, e2) ->
      check_arith_signature ctx e1;
      check_arith_signature ctx e2
  | BroadcastsTo (a, b) ->
      let _, spreads, _ = ctx in
      if not (StringSet.mem a spreads && StringSet.mem b spreads) then
        raise (KindError "BroadcastsTo needs already-bound spread vars")

let check_signature (sg : signature) : unit =
  let ((vars, spread_vars, param_vars) as ctx) =
    check_args_signature sg.params
  in
  List.iter (check_constr_signature ctx) (sg.requires @ sg.inferred);
  List.iter (check_constr_signature ctx) sg.invariant;

  (* exists dims behave like dimension variables bound by the parameters *)
  let vars =
    List.fold_left
      (fun vars x ->
        if
          StringSet.mem x vars
          || StringSet.mem x spread_vars
          || StringMap.mem x param_vars
        then raise (KindError ("Existential " ^ x ^ " shadows another name"))
        else StringSet.add x vars)
      vars sg.exists
  in
  let ctx = (vars, spread_vars, param_vars) in
  List.iter (check_constr_signature ctx) (sg.ensures @ sg.passes);

  let rec check_ret = function
    | TypeInt | TypeLiteralInt _ -> ()
    | IntExpr e -> check_arith_signature ctx e
    | TypeTuple ts -> List.iter check_ret ts
    | TypeOptional (TypeOptional _) ->
        raise (KindError "Optional of an Optional isn't supported")
    | TypeOptional t -> check_ret t
    | Nparray l | TypeShape l ->
        ignore
          (List.fold_left
             (fun acc e ->
               match e with
               | BroadcastDim x ->
                   (* in a return type, #x is x or 1 for an x the parameters
                      bound: it can't bind x itself *)
                   let vars, _, params = acc in
                   if not (StringSet.mem x vars || is_int_param x params) then
                     raise
                       (KindError
                          ("A broadcastable dim " ^ string_of_entry e
                         ^ " in the return type needs " ^ x
                         ^ " to be bound by a parameter"));
                   acc
               | e -> check_entry_signature acc e false)
             ctx l)
  in
  check_ret sg.ret

(* the value of an integer parameter's argument as a Z3 expression, if known *)
let int_param_expr (x : string) (param_mapping : arg StringMap.t) :
    Z3.Expr.expr option =
  match StringMap.find_opt x param_mapping with
  | Some (LiteralInt i) -> Some (mk_int_numeral i)
  | Some (SymInt v) -> Some (Z3utils.mk_int v)
  | _ -> None

let get_concrete_indices (indices : (string, int) either list)
    (param_mapping : arg StringMap.t) : int list =
  List.map
    (fun index ->
      match index with
      | Left s ->
          (* a symbolic int is fine as long as the constraints pin it down *)
          begin match
            Option.bind (int_param_expr s param_mapping) Z3utils.determined_int
          with
          | Some i -> i
          | None ->
              raise
                (TypeError ("Index " ^ s ^ " must have a statically known value"))
          end
      | Right asdf -> asdf)
    indices

(* the position python index i refers to in items, provided no list variable
   makes it ambiguous. for insertion, the list is one longer *)
let resolve_index ?(insert = false) (items : string list) (i : int) : int option
    =
  let len = List.length items + if insert then 1 else 0 in
  let p = Utils.normalize_index len i in
  (* positions whose lengths the index depends on: before it for i >= 0,
     from it to the end for i < 0 *)
  let depends j = if i >= 0 then j < p || ((not insert) && j = p) else j >= p in
  if p < 0 || p >= len then None
  else if
    List.exists Fun.id
      (List.mapi (fun j x -> depends j && Z3utils.is_list_var x) items)
  then None
  else Some p

let resolve_indices (items : string list) (indices : int list) : int list option
    =
  List.fold_right
    (fun i acc ->
      Option.bind acc (fun acc ->
          Option.map (fun p -> p :: acc) (resolve_index items i)))
    indices (Some [])

type dim_error =
  | Unknown_param of string (* an integer parameter with no known value *)
  | Bad_divisor of entry (* a divisor not provably positive *)
  | Bad_index of entry * string list (* A[i] out of range or ambiguous *)

let show_dim_error = function
  | Unknown_param x -> "integer parameter " ^ x ^ " has no known value"
  | Bad_divisor e -> "divisor " ^ string_of_entry e ^ " may not be positive"
  | Bad_index (e, dims) ->
      string_of_entry e ^ " is undefined for " ^ string_of_dims dims

let prove_positive (e : Z3.Expr.expr) : bool =
  Z3utils.prove (Z3.Arithmetic.mk_gt Z3utils.ctx e (mk_int_numeral 0))

let product (es : Z3.Expr.expr list) : Z3.Expr.expr =
  match es with
  | [] -> mk_int_numeral 1
  | [ e ] -> e
  | es -> Z3.Arithmetic.mk_mul Z3utils.ctx es

(* the factors of a term of a sum, as it's written. Z3 may nest products *)
let rec monomial (t : Z3.Expr.expr) : Z3.Expr.expr list =
  if Z3.Arithmetic.is_mul t then List.concat_map monomial (Z3.Expr.get_args t)
  else [ t ]

(* es without each of fs, if they're all there *)
let without (fs : Z3.Expr.expr list) (es : Z3.Expr.expr list) :
    Z3.Expr.expr list option =
  List.fold_left
    (fun es f ->
      Option.bind es (fun es ->
          match List.partition (Z3.Expr.equal f) es with
          | _ :: same, others -> Some (same @ others)
          | [], _ -> None))
    (Some es) fs

(* the factors that a sum's terms share, and what's left of it: n and 1 + k, for
   n + n * k. only names are looked for, and not numbers *)
let common_factors (sum : Z3.Expr.expr) : Z3.Expr.expr list * Z3.Expr.expr =
  let terms = List.map monomial (Z3.Expr.get_args sum) in
  let shared =
    List.fold_left
      (fun shared f ->
        if
          (not (Z3.Arithmetic.is_int_numeral f))
          && List.for_all (fun t -> without (f :: shared) t <> None) terms
        then f :: shared
        else shared)
      []
      (match terms with t :: _ -> t | [] -> [])
  in
  let left =
    List.map (fun t -> product (Option.get (without shared t))) terms
  in
  (shared, Z3.Expr.simplify (Z3.Arithmetic.mk_add Z3utils.ctx left) None)

(* e's factors, seeing through dims that were computed as products, and through
   sums that are: t padded to a multiple of n is n * (1 + (t - 1) // n) *)
let rec factors (e : Z3.Expr.expr) : Z3.Expr.expr list =
  if Z3.Arithmetic.is_mul e then List.concat_map factors (Z3.Expr.get_args e)
  else
    match
      if Z3.Expr.is_const e then
        Hashtbl.find_opt Z3utils.definitions (Z3.Expr.to_string e)
      else None
    with
    | Some e' when Z3.Arithmetic.is_mul e' || Z3.Expr.is_const e' -> factors e'
    | _ -> (
        let sum = Z3utils.written_out e in
        if Z3.Arithmetic.is_mul sum then factors sum
        else if not (Z3.Arithmetic.is_add sum) then [ e ]
        else
          match common_factors sum with
          | [], _ -> [ e ]
          | shared, left -> shared @ [ left ])

let divides_expr (b : Z3.Expr.expr) (a : Z3.Expr.expr) : Z3.Expr.expr =
  let ctx = Z3utils.ctx in
  Z3.Boolean.mk_eq ctx
    (Z3.Arithmetic.mk_mul ctx [ b; Z3.Arithmetic.mk_div ctx a b ])
    a

(* b and a, for a fact that divides_expr made *)
let divides_args (fact : Z3.Expr.expr) : (Z3.Expr.expr * Z3.Expr.expr) option =
  if not (Z3.Boolean.is_eq fact) then None
  else
    match Z3.Expr.get_args fact with
    | [ product; a ] when Z3.Arithmetic.is_mul product -> (
        match Z3.Expr.get_args product with
        | [ b; q ] when Z3.Arithmetic.is_idiv q -> (
            match Z3.Expr.get_args q with
            | [ a'; b' ] when Z3.Expr.equal a a' && Z3.Expr.equal b b' ->
                Some (b, a)
            | _ -> None)
        | _ -> None)
    | _ -> None

(* facts that a % b == 0 which were assumed in this body, as b and a. they may
   not hold here, as in the other branch of an if: they're only what to try *)
let divides_seen : (Z3.Expr.expr * Z3.Expr.expr) list ref = ref []

(* assume what an assert or a signature says *)
let learn (fact : Z3.Expr.expr) : unit =
  Z3utils.add [ fact ];
  Option.iter (fun r -> divides_seen := r :: !divides_seen) (divides_args fact)

let is_number (e : Z3.Expr.expr) : bool = Z3utils.determined_int e <> None

(* the factors left of total and of rest once each factor of rest that
   provably equals one of total's cancels it. one that's known to divide one of
   total's leaves the quotient: h * w // n is h // n * w, if h % n == 0 *)
let cancel_factors (total : Z3.Expr.expr) (rest : Z3.Expr.expr) :
    Z3.Expr.expr list * Z3.Expr.expr list =
  let rec cancel same ts unmatched = function
    | [] -> (ts, unmatched)
    | f :: fs -> (
        match List.find_opt (same f) ts with
        | Some g -> cancel same (List.filter (fun t -> t != g) ts) unmatched fs
        | None -> cancel same ts (f :: unmatched) fs)
  in
  (* the same ones first, which takes no proof *)
  let same f =
    let f' = Z3utils.written_out f in
    fun t -> Z3.Expr.equal f t || Z3.Expr.equal f' (Z3utils.written_out t)
  in
  let ts, unmatched = cancel same (factors total) [] (factors rest) in
  let divided (ts, unmatched) f =
    let divides t =
      List.exists
        (fun (b, a) -> Z3.Expr.equal b f && Z3.Expr.equal a t)
        !divides_seen
      && Z3utils.prove (divides_expr f t)
    in
    match List.find_opt divides ts with
    | Some t ->
        let q = Z3.Arithmetic.mk_div Z3utils.ctx t f in
        (q :: List.filter (fun t' -> t' != t) ts, unmatched)
    | None -> (ts, f :: unmatched)
  in
  let ts, unmatched = List.fold_left divided (ts, []) unmatched in
  let left, unmatched = cancel Z3utils.prove_int_eq ts [] unmatched in
  (* one that's only the same number as another because of what's assumed *)
  let gone = List.filter (fun t -> not (List.memq t left)) ts in
  (Z3utils.times_number 1 ~numbers:(List.filter is_number gone) left, unmatched)

(* the number that a size is by definition, not by what's assumed of others *)
let defined_int (e : Z3.Expr.expr) : int option =
  let e = Z3utils.written_out e in
  if Z3.Arithmetic.is_int_numeral e then Z3utils.determined_int e else None

(* ts without unmatched, where that's all numbers that divide the numbers in ts.
   value gives those *)
let numbers_cancelled (value : Z3.Expr.expr -> int option)
    (ts : Z3.Expr.expr list) (unmatched : Z3.Expr.expr list) :
    Z3.Expr.expr option =
  if List.exists (fun u -> value u = None) unmatched then None
  else
    let numbers, others = List.partition (fun t -> value t <> None) ts in
    let times = List.fold_left (fun a t -> a * Option.get (value t)) 1 in
    let n = times numbers and k = times unmatched in
    if k = 0 || n mod k <> 0 then None
    else
      let numbers = numbers @ unmatched in
      Some (product (Z3utils.times_number (n / k) ~numbers others))

(* total // rest, for a positive rest, where rest's factors are some of
   total's: (d * h) // h = d, which the solver can't always find. a number
   left of rest must divide total's *)
let cancelled (total : Z3.Expr.expr) (rest : Z3.Expr.expr) : Z3.Expr.expr option
    =
  let ts, unmatched = cancel_factors total rest in
  match numbers_cancelled defined_int ts unmatched with
  | Some q -> Some q
  (* h // 2 stays that, where h is only assumed to be 64 *)
  | None when defined_int rest <> None -> None
  | None -> numbers_cancelled Z3utils.determined_int ts unmatched

(* whether a sum is written with a minus first, like 1 - t. which of its terms is
   first doesn't matter, as long as it's the same one for t - 1 *)
let negative (e : Z3.Expr.expr) : bool =
  let term t =
    let numbers, others =
      List.partition Z3.Arithmetic.is_int_numeral (monomial t)
    in
    let minus k =
      String.starts_with ~prefix:"-" (Z3.Arithmetic.Integer.numeral_to_string k)
    in
    ( String.concat " " (List.sort compare (List.map Z3.Expr.to_string others)),
      List.exists minus numbers )
  in
  let terms =
    List.map term (if Z3.Arithmetic.is_add e then Z3.Expr.get_args e else [ e ])
  in
  match List.sort compare (List.filter (fun (t, _) -> t <> "") terms) with
  | (_, minus) :: _ -> minus
  | [] -> false

(* total // rest, for a positive rest, written in one way where there are many,
   as the solver can't tell that they're equal unless rest is a number:
   - (h - p) // p = h // p - 1, which a convolution whose stride is its kernel's
     size gives
   - -t // n = -1 - (t - 1) // n, which padding t to a multiple of n gives *)
let rec floor_div ?(flipped = false) (total : Z3.Expr.expr)
    (rest : Z3.Expr.expr) : Z3.Expr.expr =
  match cancelled total rest with
  | Some q -> q
  | None -> (
      let ctx = Z3utils.ctx in
      let plain = Z3.Arithmetic.mk_div ctx total rest in
      if Z3.Arithmetic.is_int_numeral rest then plain
      else
        let sum = Z3utils.written_out total in
        let flip e =
          if (not flipped) && negative e then
            let one = mk_int_numeral 1 in
            let less =
              Z3.Arithmetic.mk_sub ctx
                [ Z3.Arithmetic.mk_unary_minus ctx e; one ]
            in
            Some
              (Z3.Arithmetic.mk_sub ctx
                 [
                   mk_int_numeral (-1);
                   floor_div ~flipped:true (Z3.Expr.simplify less None) rest;
                 ])
          else None
        in
        let ks, others =
          List.partition_map
            (fun t ->
              match without (factors rest) (factors t) with
              | Some k -> Either.Left (product k)
              | None -> Either.Right t)
            (if Z3.Arithmetic.is_add sum then Z3.Expr.get_args sum else [ sum ])
        in
        match (ks, others) with
        | [], _ -> Option.value ~default:plain (flip sum)
        | _, [] -> Z3.Arithmetic.mk_add ctx ks
        | _ ->
            let left = Z3.Arithmetic.mk_add ctx others in
            let left = Z3.Expr.simplify left None in
            Z3.Arithmetic.mk_add ctx (floor_div left rest :: ks))

(* translate an arithmetic dimension into a Z3 expression. positive decides
   whether a divisor is positive (an assert may infer it) *)
let rec expr_of_dim ?(positive = prove_positive) (s : entry)
    ((var_mapping, spread_mapping, param_mapping) as mapping : mapping_type) :
    (Z3.Expr.expr, dim_error) result =
  let ( let* ) = Result.bind in
  let expr_of_dim = expr_of_dim ~positive in
  let binop mk e1 e2 =
    let* l = expr_of_dim e1 mapping in
    let* r = expr_of_dim e2 mapping in
    Ok (mk l r)
  in
  match s with
  | Id x -> (
      match StringMap.find_opt x var_mapping with
      | Some e -> Ok e
      | None ->
          Option.to_result ~none:(Unknown_param x)
            (int_param_expr x param_mapping))
  | Int i -> Ok (mk_int_numeral i)
  | Add (s1, s2) ->
      binop (fun l r -> Z3.Arithmetic.mk_add Z3utils.ctx [ l; r ]) s1 s2
  | Sub (s1, s2) ->
      binop (fun l r -> Z3.Arithmetic.mk_sub Z3utils.ctx [ l; r ]) s1 s2
  | Mul (s1, s2) ->
      binop (fun l r -> Z3.Arithmetic.mk_mul Z3utils.ctx [ l; r ]) s1 s2
  | Div (s1, s2) ->
      let* l = expr_of_dim s1 mapping in
      let* r = expr_of_dim s2 mapping in
      (* z3 integer division is floor division for positive divisors *)
      if positive r then Ok (floor_div l r) else Error (Bad_divisor s2)
  | Min (s1, s2) ->
      binop
        (fun l r ->
          Z3.Boolean.mk_ite Z3utils.ctx
            (Z3.Arithmetic.mk_le Z3utils.ctx l r)
            l r)
        s1 s2
  | Max (s1, s2) ->
      binop
        (fun l r ->
          Z3.Boolean.mk_ite Z3utils.ctx
            (Z3.Arithmetic.mk_le Z3utils.ctx l r)
            r l)
        s1 s2
  | Prod a -> (
      let factor x =
        if Z3utils.is_list_var x then Z3utils.prod_of_list x
        else Z3utils.mk_int x
      in
      match
        List.map factor (Z3utils.expand (StringMap.find a spread_mapping))
      with
      | [] -> Ok (mk_int_numeral 1)
      | [ d ] -> Ok d
      | ds -> Ok (Z3.Arithmetic.mk_mul Z3utils.ctx ds))
  | Index (a, i) -> (
      let items = Z3utils.expand (StringMap.find a spread_mapping) in
      match
        Option.bind
          (resolve_index items
             (List.hd (get_concrete_indices [ i ] param_mapping)))
          (fun p ->
            let d = List.nth items p in
            if Z3utils.is_list_var d then None else Some d)
      with
      | Some d -> Ok (Z3utils.mk_int d)
      | None -> Error (Bad_index (s, items)))
  | Rank a ->
      let lists, dims =
        List.partition Z3utils.is_list_var
          (Z3utils.expand (StringMap.find a spread_mapping))
      in
      if lists = [] then Ok (mk_int_numeral (List.length dims))
      else
        Ok
          (Z3.Arithmetic.mk_add Z3utils.ctx
             (mk_int_numeral (List.length dims)
             :: List.map Z3utils.rank_of_list lists))
  | _ -> raise (TypeError "Called with wrong argument")

let all_ones (l : string list) =
  List.for_all
    (fun x ->
      (not (Z3utils.is_list_var x))
      && Z3utils.prove_int_eq (Z3utils.mk_int x) (mk_int_numeral 1))
    l

(* the number of dims in l, as a solver term *)
let length_expr (l : string list) : Z3.Expr.expr =
  let lists, dims = List.partition Z3utils.is_list_var l in
  Z3.Arithmetic.mk_add Z3utils.ctx
    (mk_int_numeral (List.length dims) :: List.map Z3utils.rank_of_list lists)

(* why an argument doesn't match. Fixed: two sizes differ whatever the sizes that
   aren't known are, like a layer's 64 given another's 32, or h given 2 * h, once
   the layers before got what they need. so
   whatever a function is given, a call that gets there fails. (what a stub
   asserts may be more than PyTorch needs, so that's never Fixed.) Rank: there are
   too many or too few dims, or it's an int and not an array. Unsure: anything else. *)
type reason = Fixed | Rank | Unsure

(* those of the call being matched, one for each way that was tried *)
let reasons : reason list ref = ref []

(* what's known of the error messages of this statement *)
let judged : (string, reason) Hashtbl.t = Hashtbl.create 16

let judge (message : string) : unit =
  Hashtbl.replace judged message
    (if !reasons = [] || List.mem Unsure !reasons then Unsure
     else if List.mem Fixed !reasons then Fixed
     else Rank)

let sizes_clash (a : Z3.Expr.expr) (b : Z3.Expr.expr) : bool =
  Z3utils.always_differ ~ones:true a b

let dims_clash (a : string list) (b : string list) : bool =
  let single = List.for_all (fun d -> not (Z3utils.is_list_var d)) in
  List.compare_lengths a b = 0
  && single a && single b
  && List.exists2
       (fun x y -> sizes_clash (Z3utils.mk_int x) (Z3utils.mk_int y))
       a b

(* the message in m, which may start with where it's from, of a Fixed error *)
let fixed_in (m : string) : string option =
  Hashtbl.fold
    (fun message why found ->
      if why = Fixed && String.ends_with ~suffix:message m then Some message
      else found)
    judged None

let raise_judged (why : reason) (message : string) : 'a =
  reasons := [ why ];
  judge message;
  raise (TypeError message)

(* whether the last dims that didn't broadcast were two such sizes *)
let broadcast_clash = ref false

(* right-aligned numpy broadcasting of two dimension lists. each aligned pair
   must provably be equal or have a 1; the result is ite(x = 1, y, x) *)
let broadcast_pair (a : string list) (b : string list) : string list option =
  let one = mk_int_numeral 1 in
  let rec go ra rb acc =
    (* the rest of long broadcasts against 1s and is unchanged, if long
       provably has at least as many dims *)
    let absorbs long ones =
      all_ones ones
      && Z3utils.prove
           (Z3.Arithmetic.mk_ge Z3utils.ctx (length_expr long)
              (mk_int_numeral (List.length ones)))
    in
    match (ra, rb) with
    | [], rest | rest, [] -> Some (List.rev_append rest acc)
    (* otherwise a list variable only broadcasts with itself: anything else
       would depend on its unknown length *)
    | x :: ra', y :: rb' when Z3utils.is_list_var x || Z3utils.is_list_var y ->
        if x = y then go ra' rb' (x :: acc)
        else if absorbs ra rb then Some (List.rev_append ra acc)
        else if absorbs rb ra then Some (List.rev_append rb acc)
        else None
    | x :: ra', y :: rb' ->
        let ex, ey = (Z3utils.mk_int x, Z3utils.mk_int y) in
        let eq = Z3.Boolean.mk_eq Z3utils.ctx in
        if
          not
            (Z3utils.prove
               (Z3.Boolean.mk_or Z3utils.ctx [ eq ex ey; eq ex one; eq ey one ]))
        then (
          broadcast_clash := Z3utils.always_differ ~ones:false ex ey;
          None)
        else
          let r =
            if Z3utils.prove_int_eq ex ey || Z3utils.prove_int_eq ey one then x
            else if Z3utils.prove_int_eq ex one then y
            else
              Z3utils.add_to_solver
                (Z3.Boolean.mk_ite Z3utils.ctx (eq ex one) ey ex)
          in
          go ra' rb' (r :: acc)
  in
  go (List.rev a) (List.rev b) []

(* jaxtyping's *#A: l broadcasts to target if, right-aligned, it has no more
   dims and each is 1 or equal to target's. a list variable must be target's
   own, or a body's *#B for a B that ends target *)
let broadcasts_to (l : string list) (target : string list) : bool =
  let one = mk_int_numeral 1 in
  let same x y =
    if Z3utils.is_list_var x || Z3utils.is_list_var y then x = y
    else Z3utils.prove_int_eq (Z3utils.mk_int x) (Z3utils.mk_int y)
  in
  let ends_with t rest =
    let t = Z3utils.expand t in
    let n = List.length rest - List.length t in
    n >= 0 && List.for_all2 same t (snd (Utils.take_n rest n))
  in
  let rec go rl rt =
    match (rl, rt) with
    | [], _ -> true
    (* 1s broadcast to at least as many dims, whatever they are *)
    | _
      when all_ones rl
           && Z3utils.prove
                (Z3.Arithmetic.mk_ge Z3utils.ctx (length_expr rt)
                   (mk_int_numeral (List.length rl))) ->
        true
    | x :: rl', y :: rt' when x = y -> go rl' rt'
    | [ x ], _ when Z3utils.is_list_var x -> (
        match Hashtbl.find_opt Z3utils.broadcast_targets x with
        | Some t -> ends_with t (List.rev rt)
        | None -> false)
    | x :: _, _ when Z3utils.is_list_var x -> false
    | _, y :: _ when Z3utils.is_list_var y -> false
    | x :: rl', y :: rt' ->
        let ex = Z3utils.mk_int x in
        Z3utils.prove
          (Z3.Boolean.mk_or Z3utils.ctx
             [
               Z3.Boolean.mk_eq Z3utils.ctx ex (Z3utils.mk_int y);
               Z3.Boolean.mk_eq Z3utils.ctx ex one;
             ])
        && go rl' rt'
    | _ :: _, [] -> false
  in
  go (List.rev (Z3utils.expand l)) (List.rev (Z3utils.expand target))

(* list-valued dimensions computed from already-bound spreads. None means
   the computation is undefined for these spreads *)
let derived_dims (e : entry)
    ((_, spread_mapping, param_mapping) as mapping : mapping_type) :
    string list option =
  let spread v = Z3utils.expand (StringMap.find v spread_mapping) in
  (* a new dimension variable for an arithmetic entry, if provably natural *)
  let new_dim d =
    match expr_of_dim d mapping with
    | Ok e
      when Z3utils.prove (Z3.Arithmetic.mk_ge Z3utils.ctx e (mk_int_numeral 0))
      ->
        let d = Z3utils.add_to_solver e in
        (* named by its value, e.g. 3 * d - 2 * d for split's last piece *)
        if not (Hashtbl.mem Z3utils.dim_labels d) then
          Z3utils.label_dim d (lazy (string_of_expr (Z3.Expr.simplify e None)));
        Some d
    | _ -> None
  in
  (* apply f to v's dims and the resolved positions of indices *)
  let at v indices f =
    let items = spread v in
    Option.bind
      (resolve_indices items (get_concrete_indices indices param_mapping))
      (f items)
  in
  match e with
  | Drop (v, indices) -> at v indices Utils.drop
  | Keep (v, indices) -> at v indices Utils.keep
  | Broadcasted names -> (
      match List.map spread names with
      | [] -> None
      | first :: rest ->
          List.fold_left
            (fun acc l -> Option.bind acc (fun acc -> broadcast_pair acc l))
            (Some first) rest)
  | Permute (v, indices) ->
      if List.exists Z3utils.is_list_var (spread v) then None
      else at v indices Utils.permute
  (* each index must resolve to a dim, but list variables may sit between or
     around them: [a, *L, b] swapped at 0 and -1 is [b, *L, a] *)
  | Swap (v, i, j) -> at v [ i; j ] Utils.swap
  | SetAt (v, indices, d) ->
      Option.bind (new_dim d) (fun d ->
          at v indices (fun items ps -> Utils.set_at items ps d))
  | InsertAt (v, index, d) ->
      Option.bind (new_dim d) (fun d ->
          let items = spread v in
          match get_concrete_indices [ index ] param_mapping with
          | [ i ] ->
              Option.bind (resolve_index ~insert:true items i) (fun p ->
                  Utils.insert_at items p d)
          | _ -> None)
  | _ -> invalid_arg "derived_dims"

(* if s2 starts with dimensions provably equal to l, return the rest *)
let strip_equal_prefix (l : string list) (s2 : string list) : string list option
    =
  let l = Z3utils.expand l and s2 = Z3utils.expand s2 in
  if List.length l > List.length s2 then None
  else
    let front, back = Utils.take_n s2 (List.length l) in
    if
      List.for_all2
        (fun x y ->
          (* list variables are only equal to themselves *)
          if Z3utils.is_list_var x || Z3utils.is_list_var y then x = y
          else Z3utils.prove_int_eq (Z3utils.mk_int x) (Z3utils.mk_int y))
        l front
    then Some back
    else None

(* the first failure in the furthest parameter reached, reported when nothing
   matches. preferring the first failure means spreads are read as capturing
   as little as possible. messages are lazy because backtracking fails often *)
type failure = { param_index : int; message : unit -> string }

let best_failure : failure option ref = ref None

(* what is being matched, e.g. "parameter X", with its type and argument *)
let current_params : (string * typ * arg) array ref = ref [||]

let fail ?(why = Unsure) (restfunargstyps : (string * typ) list)
    (message : unit -> string) : 'a option =
  reasons := why :: !reasons;
  let index = Array.length !current_params - List.length restfunargstyps - 1 in
  (match !best_failure with
  | Some best when best.param_index >= index -> ()
  | _ ->
      let what, typ, arg = !current_params.(index) in
      best_failure :=
        Some
          {
            param_index = index;
            message =
              (fun () ->
                what ^ " (" ^ string_of_typ typ ^ ", given " ^ string_of_arg arg
                ^ "): " ^ message ());
          });
  None

(* the spreads a derived dimension reads, with their values *)
let explain_spreads (e : entry) ((_, spread_mapping, _) : mapping_type) : string
    =
  let names =
    match e with
    | Drop (a, _)
    | Keep (a, _)
    | Permute (a, _)
    | Swap (a, _, _)
    | SetAt (a, _, _)
    | InsertAt (a, _, _)
    | Spread a
    | Broadcast a
    | Prod a
    | Rank a ->
        [ a ]
    | Broadcasted l -> l
    | _ -> []
  in
  String.concat ", "
    (List.map
       (fun a ->
         a ^ " = "
         ^
         match StringMap.find_opt a spread_mapping with
         | Some l -> string_of_dims l
         | None -> "?")
       names)

(* unfold a list variable for the rest of the match, undoing it if that fails *)
let with_unfolding ~(right : bool) (x : string) (k : unit -> 'a option) :
    'a option =
  let saved = !Z3utils.unfoldings in
  Z3utils.unfold ~right x;
  match k () with
  | Some r -> Some r
  | None ->
      Z3utils.unfoldings := saved;
      None

let rec check_app' (funargtyps : (string * typ) list) (argtyps : arg list)
    (mappings : mapping_type) : mapping_type option =
  match (funargtyps, argtyps) with
  | [], [] -> Some mappings
  | (_, funargtyp) :: restfunargtyps, argtyp :: restargtyps ->
      check_and_update_mapping funargtyp argtyp mappings restfunargtyps
        restargtyps
  | _ -> failwith "impossible"

and check_and_update_mapping (curr_typ : typ) (l2 : arg)
    (mapping : mapping_type) (restfunargstyps : (string * typ) list)
    (restargtyps : arg list) : mapping_type option =
  let mismatch () =
    fail ~why:Rank restfunargstyps (fun () ->
        match curr_typ with
        | Nparray _ -> "expected an array"
        | TypeShape _ -> "expected a shape"
        | _ -> "expected an int")
  in
  match (curr_typ, l2) with
  (* the type is int and an int was provided *)
  | TypeInt, (LiteralInt _ | Int | SymInt _ | Dimensions [])
  | Nparray [], (LiteralInt _ | Int | SymInt _) ->
      check_app' restfunargstyps restargtyps mapping
  | TypeLiteralInt i, LiteralInt j when i = j ->
      check_app' restfunargstyps restargtyps mapping
  | TypeLiteralInt i, SymInt v
    when Z3utils.prove_int_eq (Z3utils.mk_int v) (mk_int_numeral i) ->
      check_app' restfunargstyps restargtyps mapping
  (* the int must provably equal the expression *)
  | IntExpr e, (LiteralInt _ | SymInt _) ->
      let value =
        match l2 with
        | LiteralInt i -> mk_int_numeral i
        | SymInt v -> Z3utils.mk_int v
        | _ -> failwith "impossible"
      in
      begin match expr_of_dim e mapping with
      | Ok expected
        when Z3.Expr.equal
               (Z3utils.multiplied_out expected)
               (Z3utils.multiplied_out value)
             || Z3utils.prove_int_eq expected value ->
          check_app' restfunargstyps restargtyps mapping
      | Ok expected ->
          fail restfunargstyps (fun () ->
              "expected an int equal to "
              ^ with_value (string_of_entry e) expected
              ^ ", got " ^ string_of_expr value)
      | Error err -> fail restfunargstyps (fun () -> show_dim_error err)
      end
  (* a shape is matched like an array's *)
  | TypeShape l1, Sizes l2 ->
      check_and_update_mapping (Nparray l1) (Dimensions l2) mapping
        restfunargstyps restargtyps
  (* the type is nparray and list of dimensions was provided *)
  | Nparray l1, Dimensions l2 ->
      let attempt l2 =
        match (l1, l2) with
        | [], [] -> check_app' restfunargstyps restargtyps mapping
        | [], extra ->
            let why =
              if List.exists Z3utils.is_list_var extra then Unsure else Rank
            in
            fail ~why restfunargstyps (fun () ->
                Printf.sprintf
                  "%d more dimension(s) than the signature allows: %s"
                  (List.length extra) (string_of_dims extra))
        (* even with no dimensions left, h may be a spread that captures [] *)
        | h :: t, args ->
            check_and_update_individual_mapping h args mapping restfunargstyps
              restargtyps t
      in
      (* if nothing matches, a list variable provably nonempty may be split
         into [*B', b] to expose its last dim, e.g. for batched matmul *)
      let rec with_unfoldings l2 =
        let l2 = Z3utils.expand l2 in
        match attempt l2 with
        | Some m -> Some m
        | None ->
            List.find_map
              (fun x ->
                with_unfolding ~right:true x (fun () -> with_unfoldings l2))
              (List.filter Z3utils.can_unfold l2)
      in
      let one_dim = function
        | Spread _ | Broadcast _ | Broadcasted _ | Drop _ | Keep _ | Permute _
        | Swap _ | SetAt _ | InsertAt _ ->
            false
        | _ -> true
      in
      let earlier = !reasons in
      let found = with_unfoldings l2 in
      if
        found = None && List.for_all one_dim l1
        && (not (List.exists Z3utils.is_list_var l2))
        && List.compare_lengths l1 l2 <> 0
      then reasons := Rank :: earlier;
      found
  (* no other pairing is well-typed *)
  | _, _ -> mismatch ()

and check_and_update_individual_mapping (s1 : entry) (* the signature's type *)
    (s2 : string list) (* the remaining things in the argument *)
    ((var_mapping, spread_mapping, param_mapping) as mapping : mapping_type)
    (* the mappings thus far *) (restfunargstyps : (string * typ) list)
    (restargtyps : arg list) (restentries : entry list) : mapping_type option =
  let fail_here ?why message = fail ?why restfunargstyps message in
  let too_few () =
    fail_here ~why:Rank (fun () ->
        "ran out of dimensions matching " ^ string_of_entry s1)
  in
  let expected_got ?value (expected : unit -> string) (got : string) =
    let why =
      match value with
      | Some e when sizes_clash e (Z3utils.mk_int got) -> Fixed
      | _ -> Unsure
    in
    fail_here ~why (fun () ->
        "expected " ^ expected () ^ ", got " ^ string_of_dim got)
  in
  let continue_with t mapping =
    check_and_update_mapping (Nparray restentries) (Dimensions t) mapping
      restfunargstyps restargtyps
  in
  (* the ways a run of dims can take a prefix of s2. when nothing follows, or
     single dims follow and the argument has no list variables, only one split
     can match, so try it first: a mismatch is then reported where it is, not
     after giving the run no dims *)
  let splits_fitting_first () =
    let splits = Utils.all_splits s2 in
    let single = function
      | Id _ | Int _ | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _
      | Rank _ | Index _ | BroadcastDim _ ->
          true
      | _ -> false
    in
    if
      restentries = []
      || List.for_all single restentries
         && not (List.exists Z3utils.is_list_var s2)
    then
      let n = List.length s2 - List.length restentries in
      let fits, others =
        List.partition (fun (front, _) -> List.length front = n) splits
      in
      fits @ others
    else splits
  in
  match s1 with
  | Id _ | Int _ | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _
  | Rank _ | Index _ | BroadcastDim _
    when match s2 with h :: _ -> Z3utils.is_list_var h | [] -> false ->
      let h = List.hd s2 in
      let unknown () =
        fail_here (fun () ->
            "can't match " ^ string_of_entry s1 ^ " against " ^ string_of_dim h
            ^ ", which has an unknown number of dimensions")
      in
      (* a provably nonempty list variable can give up its first dim *)
      if Z3utils.can_unfold h then
        match
          with_unfolding ~right:false h (fun () ->
              check_and_update_individual_mapping s1 (Z3utils.expand s2) mapping
                restfunargstyps restargtyps restentries)
        with
        | Some m -> Some m
        | None -> unknown ()
      else unknown ()
  | Id x
    when (not (StringMap.mem x var_mapping)) && StringMap.mem x param_mapping ->
      (* x names an integer parameter: the dimension must equal its value *)
      begin match (s2, int_param_expr x param_mapping) with
      | [], _ -> too_few ()
      | h :: t, Some v when Z3utils.prove_int_eq v (Z3utils.mk_int h) ->
          continue_with t mapping
      | h :: _, Some v -> expected_got ~value:v (fun () -> with_value x v) h
      | h :: _, None ->
          expected_got (fun () -> x ^ " (an int of unknown value)") h
      end
  | BroadcastDim x -> (
      (* the dim is x or 1. an unbound x is bound to it, which is one of the
         values x may take *)
      match s2 with
      | [] -> too_few ()
      | h :: t -> (
          let bound =
            match StringMap.find_opt x var_mapping with
            | Some e -> Some (Ok e)
            | None when StringMap.mem x param_mapping ->
                Some
                  (Option.to_result ~none:() (int_param_expr x param_mapping))
            | None -> None
          in
          let eh = Z3utils.mk_int h in
          match bound with
          | None ->
              continue_with t
                (StringMap.add x eh var_mapping, spread_mapping, param_mapping)
          | Some (Ok v)
            when Z3utils.prove
                   (Z3.Boolean.mk_or Z3utils.ctx
                      [
                        Z3.Boolean.mk_eq Z3utils.ctx eh v;
                        Z3.Boolean.mk_eq Z3utils.ctx eh (mk_int_numeral 1);
                      ]) ->
              continue_with t mapping
          | Some (Ok v) -> expected_got (fun () -> with_value x v ^ " or 1") h
          | Some (Error ()) ->
              expected_got (fun () -> x ^ " (an int of unknown value) or 1") h))
  | Id x ->
      begin match s2 with
      | [] -> too_few ()
      | h :: t ->
          (* there are args left, take the first one *)
          begin match StringMap.find_opt x var_mapping with
          | None ->
              (* if variable is not yet mapped, store a new mapping and continue typechecking *)
              let new_var_mapping =
                StringMap.add x (Z3utils.mk_int h) var_mapping
              in
              continue_with t (new_var_mapping, spread_mapping, param_mapping)
          | Some exp ->
              (* if we mapped variable already, then try to prove it's equal to what's already stored *)
              if Z3utils.prove_int_eq exp (Z3utils.mk_int h) then
                continue_with t mapping
              else expected_got ~value:exp (fun () -> with_value x exp) h
          end
      end
  | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _ | Rank _ | Index _ ->
      begin match s2 with
      | [] -> too_few ()
      | h :: t -> (
          (* there are args left, try to prove the equality *)
          match expr_of_dim s1 mapping with
          | Ok expr_e when Z3utils.prove_int_eq expr_e (Z3utils.mk_int h) ->
              continue_with t mapping
          | Ok expr_e ->
              expected_got ~value:expr_e
                (fun () -> with_value (string_of_entry s1) expr_e)
                h
          | Error err -> fail_here (fun () -> show_dim_error err))
      end
  | Spread v ->
      (* spread operator, capturing 0 or more variables *)
      begin match StringMap.find_opt v spread_mapping with
      | None ->
          (* haven't mapped this spread variable yet *)
          let split_rem = splits_fitting_first () in

          let rec try_splits (splits : (string list * string list) list) =
            begin match splits with
            | [] -> None
            | (front, back) :: t ->
                let new_spread_mapping = StringMap.add v front spread_mapping in
                let mapping_attempt =
                  (* attempt to continue the typechecking with this mapping *)
                  continue_with back
                    (var_mapping, new_spread_mapping, param_mapping)
                in

                begin match mapping_attempt with
                | None ->
                    try_splits
                      t (* that mapping failed, try the next one instead *)
                | Some mapping ->
                    Some mapping (* the mapping succeeded through the end! *)
                end
            end
          in

          try_splits split_rem
      | Some l ->
          (* we've already mapped the spread variable to a list of vars;
             check the next dimensions are provably equal to them *)
          begin match strip_equal_prefix l s2 with
          | Some back -> continue_with back mapping
          | None ->
              let why = if dims_clash l s2 then Fixed else Unsure in
              fail_here ~why (fun () ->
                  "expected *" ^ v ^ " = " ^ string_of_dims l ^ " next, got "
                  ^ string_of_dims s2)
          end
      end
  | (SetAt (v, [ i ], Id x) | InsertAt (v, i, Id x))
    when not (StringMap.mem x var_mapping || StringMap.mem x param_mapping) -> (
      (* x isn't bound yet: it's the dim at that index *)
      let insert = match s1 with InsertAt _ -> true | _ -> false in
      let items = Z3utils.expand (StringMap.find v spread_mapping) in
      let s2 = Z3utils.expand s2 in
      match
        Option.bind
          (resolve_index ~insert items
             (List.hd (get_concrete_indices [ i ] param_mapping)))
          (List.nth_opt s2)
      with
      | Some h when not (Z3utils.is_list_var h) ->
          check_and_update_individual_mapping s1 s2
            ( StringMap.add x (Z3utils.mk_int h) var_mapping,
              spread_mapping,
              param_mapping )
            restfunargstyps restargtyps restentries
      | _ ->
          fail_here (fun () ->
              string_of_entry s1 ^ " doesn't match " ^ string_of_dims s2
              ^ ", where " ^ explain_spreads s1 mapping))
  | Drop _ | Keep _ | Broadcasted _ | Permute _ | Swap _ | SetAt _ | InsertAt _
    ->
      begin match derived_dims s1 mapping with
      | None ->
          fail_here (fun () ->
              string_of_entry s1 ^ " is undefined for "
              ^ explain_spreads s1 mapping)
      | Some l -> (
          match strip_equal_prefix l s2 with
          | Some back -> continue_with back mapping
          | None ->
              let why = if dims_clash l s2 then Fixed else Unsure in
              fail_here ~why (fun () ->
                  "expected " ^ string_of_entry s1 ^ " = " ^ string_of_dims l
                  ^ " next, got " ^ string_of_dims s2))
      end
  | Int i ->
      begin match s2 with
      (* there are no more variables to even match with *)
      | [] -> too_few ()
      (* there is at least one variable to match with *)
      | h :: t ->
          (* if we can prove that the provided integer is equal to the dimension
             in the array, continue *)
          if prove_int_eq (mk_int_numeral i) (mk_int h) then
            continue_with t mapping
          (* we can't prove it, fail *)
            else
            expected_got ~value:(mk_int_numeral i) (fun () -> string_of_int i) h
      end
  | Broadcast s ->
      (* as in jaxtyping, the dims must broadcast to *s: fewer dims are fine,
         more are not *)
      let arr = Z3utils.expand (StringMap.find s spread_mapping) in
      let rec try_splits l =
        match l with
        | [] -> None
        | (front, back) :: t ->
            if broadcasts_to front arr then
              begin match continue_with back mapping with
              | None -> try_splits t
              | Some x -> Some x
              end
            else begin
              ignore
                (fail_here (fun () ->
                     string_of_dims front ^ " doesn't broadcast to *" ^ s
                     ^ " = " ^ string_of_dims arr));
              try_splits t
            end
      in
      try_splits (splits_fitting_first ())

(* ---- inferred preconditions ---- *)

(* while checking a body with inference on, it may assume sign facts about its
   parameters when it can't prove a size is valid: an int parameter is >= 0 or
   >= 1, and a dim is >= 1. each fact it assumes becomes a requires that
   callers prove. torch raises when these facts fail, e.g. torch.ones(-1).
   only size obligations use it: an int used as a shape entry or a returned
   dim is >= 0, the other sizes of a -1 have a positive product, and a
   callee's sign-fact requires hold. relations like conv2d's kernel fitting
   the image must be proved, except two: a slice's stop being within its dim
   (see slice_dim and with_relations), and a callee's inferred relation *)
type inference = {
  mutable candidates : (Z3.Expr.expr * constr) list;
      (* stronger facts first. those about an Opaque int, named by its label,
         can't be a caller's to prove, so they're assumptions *)
  mutable inferred : constr list; (* newest first *)
  mutable names : (entry * Z3.Expr.expr) list;
      (* what relations are about: the signature's int parameters and dims,
         and then the arithmetic on them that the signature states or the body
         computes, e.g. start + n or dim // heads *)
  known : (string, entry) Hashtbl.t; (* the names of the body's computed ints *)
  mutable bounds : (entry * Z3.Expr.expr) list;
      (* what the enclosing loops' variables are at most, e.g. n - 1 and n in
         for i in range(n) *)
  mutable relations : (Z3.Expr.expr * constr) list;
      (* relations slices may need, e.g. t <= block_size (see slice_dim) *)
  mutable passed : (Z3.Expr.expr * constr) list;
      (* what the calls so far assert, about the signature's names (see
         restate). it may have been in a branch, or undone *)
  mutable path : (constr * bool) list;
      (* the tests that lead here, and whether each holds *)
  mutable returned : ((constr * bool) list * constr list) list;
      (* for each return so far, its path and what of passed holds there *)
  mutable values : (entry * Z3.Expr.expr) option list option;
      (* the ints that every return so far gives, if they're the same one of
         the signature's names, or arithmetic on them (see returned_ints) *)
}

let inference : inference option ref = ref None

(* the body's inference, where its computed ints are named. unlike inference,
   it stays on where nothing may be inferred (see without_inference) *)
let naming : inference option ref = ref None

(* the fewest candidate facts that prove e, if any do. none if it's provable *)
let facts_for (e : Z3.Expr.expr) : (Z3.Expr.expr * constr) list option =
  if Z3utils.prove e then Some []
  else
    Option.bind !inference (fun inf ->
        (* one that contradicts what's known would prove anything, like
           n >= 1 after an assert that n == 0 *)
        let open_facts =
          List.filter
            (fun (f, c) ->
              (not (List.mem c inf.inferred))
              && not (Z3utils.prove (Z3.Boolean.mk_not Z3utils.ctx f)))
            inf.candidates
        in
        let suffice facts =
          facts <> []
          && Z3utils.prove
               (Z3.Boolean.mk_implies Z3utils.ctx
                  (Z3.Boolean.mk_and Z3utils.ctx (List.map fst facts))
                  e)
        in
        if not (suffice open_facts) then None
        else
          (* drop every fact the others suffice without, stronger ones first,
             so n >= 0 is kept over n >= 1 *)
          Some
            (List.fold_left
               (fun needed f ->
                 let rest = List.filter (fun g -> g != f) needed in
                 if suffice rest then rest else needed)
               open_facts open_facts))

(* prove e, or assume the fewest candidate facts that prove it *)
let prove_or_infer (e : Z3.Expr.expr) : bool =
  match (facts_for e, !inference) with
  | None, _ -> false
  | Some facts, Some inf ->
      List.iter
        (fun (fact, c) ->
          Z3utils.add [ fact ];
          inf.inferred <- c :: inf.inferred)
        facts;
      true
  | Some _, None -> true

(* the name equal to e, or the arithmetic on names, and its value over theirs,
   which outlives the statement being checked *)
let named (inf : inference) (e : Z3.Expr.expr) : (entry * Z3.Expr.expr) option =
  let known =
    Option.bind
      (Hashtbl.find_opt inf.known (Z3.Expr.to_string e))
      (fun x -> List.find_opt (fun (y, _) -> x = y) inf.names)
  in
  match known with
  | Some _ -> known
  | None -> (
      match Z3utils.determined_int e with
      | Some k -> Some (Int k, mk_int_numeral k)
      | None -> List.find_opt (fun (_, v) -> Z3utils.prove_int_eq v e) inf.names
      )

(* a relation between two such quantities equal to a and b, e.g. Le (Id t, Id
   block_size) for a slice's stop and its dim: the fact, and the constr *)
let relation ~(strict : bool) (a : Z3.Expr.expr) (b : Z3.Expr.expr) :
    (Z3.Expr.expr * constr) option =
  Option.bind !inference (fun inf ->
      let at_most e =
        List.find_opt
          (fun (_, v) -> Z3utils.prove (Z3.Arithmetic.mk_le Z3utils.ctx e v))
          inf.bounds
      in
      (* a loop's variable isn't a name that a caller knows, but its bound may
         be: i <= n - 1 <= m *)
      let below = match named inf a with None -> at_most a | x -> x in
      match (below, named inf b) with
      (* a bound that isn't a sign fact has to be stated, e.g. k >= 2 *)
      | Some (Int _, _), _ | _, Some (Int _, _) -> None
      | Some (x, xe), Some (y, ye) when x <> y ->
          let ctx = Z3utils.ctx in
          Some
            (if strict then (Z3.Arithmetic.mk_lt ctx xe ye, Lt (x, y))
             else (Z3.Arithmetic.mk_le ctx xe ye, Le (x, y)))
      | _ -> None)

(* a % b = 0, as the constr that says it: b * (a // b) = a *)
let divides_constr (b : entry) (a : entry) : constr = Eq (Mul (b, Div (a, b)), a)

let divisibility (b : Z3.Expr.expr) (a : Z3.Expr.expr) :
    (Z3.Expr.expr * constr) option =
  Option.bind !inference (fun inf ->
      match (named inf b, named inf a) with
      | Some (Int _, _), Some (Int _, _) -> None
      | Some (x, xe), Some (y, ye) when x <> y ->
          Some (divides_expr xe ye, divides_constr x y)
      | _ -> None)

(* a relation that a statement may turn out to need (see with_relations) *)
let offer (r : (Z3.Expr.expr * constr) option) : unit =
  match (!naming, r) with
  | Some inf, Some ((_, c) as r)
    when not (List.exists (fun (_, c') -> c' = c) inf.relations) ->
      inf.relations <- inf.relations @ [ r ]
  | _ -> ()

let max_names = 60

(* whether a dividend is a sum, as in (n + k - 1) // k *)
let rec rounds : entry -> bool = function
  | Add _ | Sub _ -> true
  | Mul (a, b) | Div (a, b) -> rounds a || rounds b
  | _ -> false

(* name a computed int: e is arithmetic whose names have the values that of
   gives, and v its value, if it's a constant. a quotient like dim // heads is
   usually meant to be exact, so that's offered as a relation, but one like
   (h - 1) // 2 is meant to round *)
let name_value (value : string -> Z3.Expr.expr option) (e : entry)
    (v : Z3.Expr.expr option) : unit =
  match !naming with
  | None -> ()
  | Some inf -> (
      let ctx = Z3utils.ctx in
      let rec go = function
        | Id x -> Option.bind (value x) (named inf)
        | Int k -> Some (Int k, mk_int_numeral k)
        | Add (a, b) ->
            both (fun a b -> Add (a, b)) (Z3.Arithmetic.mk_add ctx) a b
        | Sub (a, b) ->
            both (fun a b -> Sub (a, b)) (Z3.Arithmetic.mk_sub ctx) a b
        | Mul (a, b) ->
            both (fun a b -> Mul (a, b)) (Z3.Arithmetic.mk_mul ctx) a b
        | Div (a, Int 1) -> go a
        | Div (a, b) -> (
            let q =
              both
                (fun a b -> Div (a, b))
                (function
                  | [ a; b ] -> Z3.Arithmetic.mk_div ctx a b | _ -> assert false)
                a b
            in
            match q with
            | Some (Div (_, Int 1), _) -> go a
            | Some (Div (a, b), _) when a <> b && not (rounds a) ->
                let value e = snd (List.find (fun (x, _) -> x = e) inf.names) in
                let value (e : entry) =
                  match e with Int k -> mk_int_numeral k | e -> value e
                in
                offer
                  (Some (divides_expr (value b) (value a), divides_constr b a));
                q
            | _ -> q)
        | _ -> None
      and both entry expr a b =
        match (go a, go b) with
        | Some (Int _, _), Some (Int _, _) -> None
        | Some (a, ea), Some (b, eb) ->
            let named = (entry a b, expr [ ea; eb ]) in
            if List.mem_assoc (fst named) inf.names then Some named
            else if List.length inf.names < max_names then (
              inf.names <- inf.names @ [ named ];
              Some named)
            else None
        | _ -> None
      in
      match (go e, v) with
      | Some (x, _), Some v -> Hashtbl.replace inf.known (Z3.Expr.to_string v) x
      | _ -> ())

(* assume a relation as an inferred requires, unless it contradicts what's
   known, which would make everything provable *)
let infer_relation ((fact, c) : Z3.Expr.expr * constr) : bool =
  match !inference with
  | None -> false
  | Some inf ->
      Z3utils.push ();
      Z3utils.add [ fact ];
      let sat = Z3utils.check [] <> Z3.Solver.UNSATISFIABLE in
      Z3utils.pop 1;
      if sat then (
        learn fact;
        if not (List.mem c inf.inferred) then inf.inferred <- c :: inf.inferred;
        (* so a loop can assert it again after its body (see walk) *)
        if not (List.exists (fun (_, c') -> c' = c) inf.relations) then
          inf.relations <- inf.relations @ [ (fact, c) ]);
      sat

(* prove a <= b (a < b if strict), or infer it: a sign fact (see
   prove_or_infer), or a relation between two of the signature's names. a
   callee's inferred relation, like t <= block_size, is passed on this way *)
let prove_or_infer_le ~(strict : bool) (a : Z3.Expr.expr) (b : Z3.Expr.expr) :
    bool =
  let ctx = Z3utils.ctx in
  prove_or_infer
    ((if strict then Z3.Arithmetic.mk_lt else Z3.Arithmetic.mk_le) ctx a b)
  ||
  match relation ~strict a b with
  | Some r -> infer_relation r
  | None -> false

(* the a % b == 0 that the body being checked requires, as b and a *)
let required_divides : (Z3.Expr.expr * Z3.Expr.expr) list ref = ref []

(* whether b divides a since it's required to divide a product of some of a's
   factors: 64 divides 2 * n * w if it divides n * w. it's nonlinear, so the
   solver often can't tell, and takes long to give up. it may assume it then *)
let divides_factor (b : Z3.Expr.expr) (a : Z3.Expr.expr) : bool =
  let inferred =
    match !inference with
    | None -> []
    | Some inf ->
        List.filter_map
          (fun (fact, c) ->
            if List.mem c inf.inferred then divides_args fact else None)
          inf.relations
  in
  let holds =
    List.exists
      (fun (b', a') -> Z3.Expr.equal b b' && snd (cancel_factors a a') = [])
      (inferred @ !required_divides)
  in
  if holds then Z3utils.add [ divides_expr b a ];
  holds

let prove_or_infer_divides (b : Z3.Expr.expr) (a : Z3.Expr.expr) : bool =
  divides_factor b a
  || Z3utils.prove (divides_expr b a)
  || match divisibility b a with Some r -> infer_relation r | None -> false

let without_inference (f : unit -> 'a) : 'a =
  let saved = !inference in
  inference := None;
  Fun.protect ~finally:(fun () -> inference := saved) f

(* the dims standing for a -1 in a shape, e.g. x.reshape(-1, d), until a
   requires equation of the callee determines them *)
let pending_sizes : StringSet.t ref = ref StringSet.empty

(* run f, undoing its assertions and bookkeeping if it fails. on success the
   solver keeps f's scope, which the enclosing Z3utils.scoped pops *)
let attempt (f : unit -> 'a) : 'a =
  let unfoldings = !Z3utils.unfoldings and pending = !pending_sizes in
  let trace = !Derivation.trace in
  let inferred = Option.map (fun inf -> inf.inferred) !inference in
  let level = Z3.Solver.get_num_scopes Z3utils.solver in
  Z3utils.push ();
  try f ()
  with e ->
    (* f may have left scopes of its own, from attempts that succeeded *)
    Z3utils.pop (Z3.Solver.get_num_scopes Z3utils.solver - level);
    Z3utils.unfoldings := unfoldings;
    StringSet.iter Z3utils.undefine_dim pending;
    pending_sizes := pending;
    Derivation.trace := trace;
    (match (!inference, inferred) with
    | Some inf, Some l -> inf.inferred <- l
    | _ -> ());
    raise e

(* check a statement with f. if it fails, it may need a relation that was
   offered (see slice_dim and name_value): it's checked again assuming each
   one, then as few of them as it needs, which become inferred requires *)
let with_relations (f : unit -> 'a) : 'a =
  match !inference with
  | None -> f ()
  | Some inf -> (
      try attempt f
      with TypeError _ as err ->
        let offered () =
          List.filter
            (fun (fact, c) ->
              (not (List.mem c inf.inferred)) && not (Z3utils.prove fact))
            inf.relations
        in
        let assuming rs =
          attempt (fun () ->
              if not (List.for_all infer_relation rs) then raise err;
              f ())
        in
        let suffice rs =
          match
            attempt (fun () ->
                ignore (assuming rs);
                (* undone: this only asks *)
                raise Exit)
          with
          | _ -> false
          | exception Exit -> true
          | exception TypeError _ -> false
        in
        (* f gets further with one assumed, and may then offer another *)
        let rec all fresh =
          if List.length fresh > 1 && suffice fresh then
            assuming
              (List.fold_left
                 (fun needed r ->
                   let rest = List.filter (fun r' -> r' != r) needed in
                   if suffice rest then rest else needed)
                 fresh fresh)
          else
            let more = offered () in
            if List.length more > List.length fresh then all more else raise err
        in
        let fresh = offered () in
        let rec one = function
          | [] -> all fresh
          | r :: rest -> ( try assuming [ r ] with TypeError _ -> one rest)
        in
        one fresh)

let rec mentions (x : string) (e : Z3.Expr.expr) : bool =
  (Z3.Expr.get_num_args e = 0 && Z3.Expr.to_string e = x)
  || List.exists (mentions x) (Z3.Expr.get_args e)

(* total / rest by cancelling factors, e.g. b * n * 12 / (b * 3 * 4) = n.
   nonlinear divisibility is often too hard for the solver, and these are the
   common cases. first each factor of rest that provably equals one of
   total's cancels it. then what's left of rest, unmatched, must be:
   - numbers dividing the product of total's numbers
   - or factors that multiply to some of total's, e.g. h * d_k = d_model for
     view(b, -1, h, d_k) of [b, n, d_model]
   - or each a positive divisor of one of total's factors t, which becomes
     t // u: k of n after assert n % k == 0, or else a number, as above *)
let quotient (total : Z3.Expr.expr) (rest : Z3.Expr.expr) : Z3.Expr.expr option
    =
  let ts, unmatched = cancel_factors total rest in
  let numeric ts unmatched =
    match numbers_cancelled defined_int ts unmatched with
    | Some q -> Some q
    | None -> numbers_cancelled Z3utils.determined_int ts unmatched
  in
  let grouped ts unmatched =
    let target = product unmatched in
    let rec subsets k l =
      if k = 0 then [ ([], l) ]
      else
        match l with
        | [] -> []
        | x :: l ->
            List.map (fun (s, c) -> (x :: s, c)) (subsets (k - 1) l)
            @ List.map (fun (s, c) -> (s, x :: c)) (subsets k l)
    in
    (* the fewest factors first *)
    if List.length ts > 8 then None
    else
      List.find_map
        (fun k ->
          List.find_map
            (fun (s, others) ->
              if Z3utils.prove_int_eq (product s) target then
                Some (product others)
              else None)
            (subsets k ts))
        (List.init (List.length ts) (fun i -> i + 1))
  in
  let divided ts unmatched =
    let divides u t =
      prove_positive u
      && Z3utils.prove_int_eq
           (Z3.Arithmetic.mk_mul Z3utils.ctx
              [ u; Z3.Arithmetic.mk_div Z3utils.ctx t u ])
           t
    in
    let step acc u =
      Option.bind acc (fun (ts, numbers) ->
          match List.find_opt (divides u) ts with
          | Some t ->
              let t' = Z3.Arithmetic.mk_div Z3utils.ctx t u in
              Some (List.map (fun x -> if x == t then t' else x) ts, numbers)
          | None when Z3utils.determined_int u <> None -> Some (ts, u :: numbers)
          | None -> None)
    in
    Option.bind
      (List.fold_left step (Some (ts, [])) unmatched)
      (fun (ts, numbers) -> numeric ts numbers)
  in
  List.find_map (fun f -> f ts unmatched) [ numeric; grouped; divided ]

(* determine the pending size x from total = product, where product is x times
   the other sizes: torch needs their product to be positive and to divide
   the total *)
let infer_size (x : string) (total : Z3.Expr.expr) (product : Z3.Expr.expr) :
    unit =
  let vx = Z3utils.mk_int x in
  let rest =
    Z3.Expr.simplify (Z3.Expr.substitute_one product vx (mk_int_numeral 1)) None
  in
  let times_rest = Z3.Arithmetic.mk_mul Z3utils.ctx [ vx; rest ] in
  if Z3utils.prove (Z3.Boolean.mk_eq Z3utils.ctx product times_rest) then begin
    if
      not
        (prove_or_infer
           (Z3.Arithmetic.mk_gt Z3utils.ctx rest (mk_int_numeral 0)))
    then
      raise
        (TypeError
           ("can't infer the size -1: the other sizes' product "
          ^ string_of_expr rest ^ " may be 0"));
    let q = quotient total rest in
    let () =
      match q with
      | Some q ->
          let of_ e = List.map Z3.Expr.to_string (Z3utils.unknowns e) in
          let known = of_ rest @ of_ q in
          if List.exists (fun x -> not (List.mem x known)) (of_ total) then
            Hashtbl.replace Z3utils.relative x ();
          Z3utils.define_dim x q
      | None ->
          if
            not
              (Z3utils.prove
                 (Z3.Boolean.mk_eq Z3utils.ctx
                    (Z3.Arithmetic.Integer.mk_mod Z3utils.ctx total rest)
                    (mk_int_numeral 0)))
          then (
            (* x: [n, d] as (n, h, -1) needs exactly d % h = 0. when more is
               left of the total, there's no one fact to infer *)
            (match cancel_factors total rest with
            | [ t ], [ u ] -> offer (divisibility u t)
            | _ -> ());
            raise
              (TypeError
                 ("can't infer the size -1: " ^ string_of_expr total
                ^ " may not be divisible by " ^ string_of_expr rest)));
          Z3utils.add [ Z3.Boolean.mk_eq Z3utils.ctx times_rest total ]
    in
    Z3utils.label_dim x
      (lazy
        (match q with
        | Some q -> string_of_expr q
        | None -> string_of_expr total ^ " // " ^ string_of_expr rest));
    pending_sizes := StringSet.remove x !pending_sizes
  end

let rec check_ret_type_with_mapping (rettyp : typ)
    ((var_mapping, spread_mapping, param_mapping) as mapping : mapping_type) :
    arg =
  match rettyp with
  | TypeInt -> Int
  | TypeLiteralInt i -> LiteralInt i
  | TypeTuple ts ->
      Tuple (List.map (fun t -> check_ret_type_with_mapping t mapping) ts)
  | TypeOptional t -> Maybe (check_ret_type_with_mapping t mapping)
  | TypeShape l -> (
      match check_ret_type_with_mapping (Nparray l) mapping with
      | Dimensions l -> Sizes l
      | v -> v)
  | IntExpr e -> (
      match expr_of_dim e mapping with
      | Ok e ->
          let name = Z3utils.mk_string () in
          Z3utils.define name e;
          (* labeled by its value, e.g. d for x.size(-1) *)
          Z3utils.label_dim name (lazy (string_of_expr e));
          SymInt name
      | Error (Unknown_param _) -> Int
      | Error err -> raise (TypeError (show_dim_error err)))
  | Nparray l ->
      let rec check_ret_type_with_mapping' (l : entry list) : string list =
        match l with
        | [] -> []
        | h :: t ->
            begin match h with
            | Id _ | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _
            | Rank _ | Index _ ->
                let bound_name =
                  match expr_of_dim h mapping with
                  | Ok e ->
                      (* returned dimensions must be natural numbers *)
                      if
                        not
                          (prove_or_infer
                             (Z3.Arithmetic.mk_ge Z3utils.ctx e
                                (mk_int_numeral 0)))
                      then
                        raise
                          (TypeError
                             ("Returned dimension "
                             ^ with_value (string_of_entry h) e
                             ^ " may be negative"));
                      let d = Z3utils.add_to_solver e in
                      (* named by its value, e.g. d // 2 for arange *)
                      if not (Hashtbl.mem Z3utils.dim_labels d) then
                        Z3utils.label_dim d
                          (lazy (string_of_expr (Z3.Expr.simplify e None)));
                      d
                  (* an integer parameter of unknown value yields a fresh,
                     unconstrained dimension *)
                  | Error (Unknown_param _) -> Z3utils.fresh_dim ()
                  | Error err -> raise (TypeError (show_dim_error err))
                in
                bound_name :: check_ret_type_with_mapping' t
            | Spread v ->
                let args = Z3utils.expand (StringMap.find v spread_mapping) in
                args @ check_ret_type_with_mapping' t
            | Drop _ | Keep _ | Broadcasted _ | Permute _ | Swap _ | SetAt _
            | InsertAt _ ->
                begin match
                  broadcast_clash := false;
                  derived_dims h mapping
                with
                | None ->
                    raise_judged
                      (if !broadcast_clash then Fixed else Unsure)
                      ("Cannot compute " ^ string_of_entry h ^ " for "
                     ^ explain_spreads h mapping)
                | Some res -> res @ check_ret_type_with_mapping' t
                end
            | Int i ->
                let gend_var = mk_int_var i in

                gend_var :: check_ret_type_with_mapping' t
            | BroadcastDim x ->
                (* x or 1, e.g. logits of length t or, for the last
                   position only, 1: which one isn't known here *)
                let v =
                  match expr_of_dim (Id x) mapping with
                  | Ok v -> v
                  (* an int parameter of unknown value, as for Id *)
                  | Error (Unknown_param _) ->
                      Z3utils.mk_int (Z3utils.fresh_dim ())
                  | Error err -> raise (TypeError (show_dim_error err))
                in
                let d = Z3utils.fresh_dim () in
                Z3utils.label_dim d (lazy ("#" ^ string_of_expr v));
                let ed = Z3utils.mk_int d in
                Z3utils.add
                  [
                    Z3.Boolean.mk_or Z3utils.ctx
                      [
                        Z3.Boolean.mk_eq Z3utils.ctx ed v;
                        Z3.Boolean.mk_eq Z3utils.ctx ed (mk_int_numeral 1);
                      ];
                  ];
                d :: check_ret_type_with_mapping' t
            | Broadcast _ -> raise (TypeError "Broadcast in return type")
            end
      in

      Dimensions (check_ret_type_with_mapping' l)

let rec constr_expr ?positive (c : constr) (mapping : mapping_type) :
    (Z3.Expr.expr, dim_error) result =
  let ( let* ) = Result.bind in
  let rel mk e1 e2 =
    let* l = expr_of_dim ?positive e1 mapping in
    let* r = expr_of_dim ?positive e2 mapping in
    Ok (mk Z3utils.ctx l r)
  in
  match c with
  | Eq (e1, e2) -> rel Z3.Boolean.mk_eq e1 e2
  | Le (e1, e2) -> rel Z3.Arithmetic.mk_le e1 e2
  | Lt (e1, e2) -> rel Z3.Arithmetic.mk_lt e1 e2
  | When (c, c') ->
      let* e = constr_expr ?positive c mapping in
      let implies = Z3.Boolean.mk_implies Z3utils.ctx e in
      (* a divisor only has to be positive if the first holds *)
      let positive d =
        Z3utils.prove
          (implies (Z3.Arithmetic.mk_gt Z3utils.ctx d (mk_int_numeral 0)))
      in
      let* e' = constr_expr ~positive c' mapping in
      Ok (implies e')
  | BroadcastsTo (a, b) ->
      let _, spreads, _ = mapping in
      Ok
        ((if broadcasts_to (StringMap.find a spreads) (StringMap.find b spreads)
          then Z3.Boolean.mk_true
          else Z3.Boolean.mk_false)
           Z3utils.ctx)

let rec string_of_constr (c : constr) (mapping : mapping_type) : string =
  let side e =
    match expr_of_dim e mapping with
    | Ok v -> with_value (string_of_entry e) v
    | Error _ -> string_of_entry e
  in
  let infix op e1 e2 = side e1 ^ " " ^ op ^ " " ^ side e2 in
  match c with
  | Eq (Mul (b, Div (a, b')), a') when a = a' && b = b' ->
      let atom = function
        | (Id _ | Int _) as e -> string_of_entry e
        | e -> "(" ^ string_of_entry e ^ ")"
      in
      let values =
        List.filter_map
          (fun e -> if side e = string_of_entry e then None else Some (side e))
          [ a; b ]
      in
      atom a ^ " % " ^ atom b ^ " == 0"
      ^ if values = [] then "" else " (" ^ String.concat ", " values ^ ")"
  | Eq (a, b) -> infix "=" a b
  (* a lower bound reads as n >= 0 *)
  | Le ((Int _ as a), b) -> infix ">=" b a
  | Lt ((Int _ as a), b) -> infix ">" b a
  | Le (a, b) -> infix "<=" a b
  | Lt (a, b) -> infix "<" a b
  | When (c, c') ->
      string_of_constr c' mapping ^ " if " ^ string_of_constr c mapping
  | BroadcastsTo (a, b) ->
      let _, spreads, _ = mapping in
      let dims x = string_of_dims (StringMap.find x spreads) in
      dims a ^ " broadcasts to " ^ dims b

(* assume a fact that holds. one that arrays broadcast, where the dims known
   don't show it, says nothing here (false would make everything provable) *)
let assume_constr (c : constr) (e : Z3.Expr.expr) : unit =
  match c with BroadcastsTo _ -> () | Eq _ | Le _ | Lt _ | When _ -> learn e

(* whether the solver knows that a fact is false, in code that can run *)
let refuted (c : constr) (e : Z3.Expr.expr) : bool =
  match c with
  | BroadcastsTo _ -> false
  | Eq _ | Le _ | Lt _ | When _ ->
      Z3utils.prove (Z3.Boolean.mk_not Z3utils.ctx e)
      && Z3utils.check [] <> Z3.Solver.UNSATISFIABLE

(* assume a signature's invariant about its int arguments. a fact the solver
   can't state here, like a quotient whose divisor isn't known to be positive,
   is dropped, which only assumes less *)
let assume_invariant (sg : signature) (mapping : mapping_type) : unit =
  List.iter
    (fun c ->
      match constr_expr c mapping with
      | Ok e -> assume_constr c e
      | Error _ -> ())
    sg.invariant

let rec constr_mentions (c : constr) (x : string) : bool =
  let rec entry = function
    | Id y -> x = y
    | Add (a, b) | Sub (a, b) | Mul (a, b) | Div (a, b) | Min (a, b) | Max (a, b)
      ->
        entry a || entry b
    | _ -> false
  in
  match c with
  | Eq (a, b) | Le (a, b) | Lt (a, b) -> entry a || entry b
  | When (c, c') -> constr_mentions c x || constr_mentions c' x
  | BroadcastsTo _ -> false

(* what a callee asserts, about the names of the caller's signature: its ints
   and dims are what the caller gave it, e.g. h // 2 *)
let rec restate (inf : inference) (c : constr) (mapping : mapping_type) :
    (Z3.Expr.expr * constr) option =
  let ( let* ) = Option.bind in
  let ctx = Z3utils.ctx in
  let rec go (e : entry) : (entry * Z3.Expr.expr) option =
    match parts e with
    | Some _ as named -> named
    | None -> Option.bind (Result.to_option (expr_of_dim e mapping)) (named inf)
  and parts : entry -> (entry * Z3.Expr.expr) option = function
    | Int k -> Some (Int k, mk_int_numeral k)
    | Add (a, b) -> both (fun a b -> Add (a, b)) (Z3.Arithmetic.mk_add ctx) a b
    | Sub (a, b) -> both (fun a b -> Sub (a, b)) (Z3.Arithmetic.mk_sub ctx) a b
    | Mul (a, b) -> both (fun a b -> Mul (a, b)) (Z3.Arithmetic.mk_mul ctx) a b
    | Div (a, b) ->
        let quotient = function
          | [ a; b ] -> floor_div a b
          | _ -> assert false
        in
        both (fun a b -> Div (a, b)) quotient a b
    | _ -> None
  and both entry expr a b =
    let* a, ea = go a in
    let* b, eb = go b in
    match ((entry a b : entry), a, b) with
    (* arithmetic on numbers is a number *)
    | _, Int _, Int _ ->
        let v = Z3.Expr.simplify (expr [ ea; eb ]) None in
        let* k = Z3utils.determined_int v in
        Some ((Int k : entry), v)
    | e, _, _ -> Some (e, expr [ ea; eb ])
  in
  let rel entry expr a b =
    let* a, ea = go a in
    let* b, eb = go b in
    match (a, b) with
    | Int _, Int _ -> None
    | _ -> Some (expr ctx ea eb, entry a b)
  in
  match c with
  | Eq (a, b) -> rel (fun a b -> Eq (a, b)) Z3.Boolean.mk_eq a b
  | Le (a, b) -> rel (fun a b -> Le (a, b)) Z3.Arithmetic.mk_le a b
  | Lt (a, b) -> rel (fun a b -> Lt (a, b)) Z3.Arithmetic.mk_lt a b
  | When (c, c') ->
      let* e, c = restate inf c mapping in
      let* e', c' = restate inf c' mapping in
      Some (Z3.Boolean.mk_implies ctx e e', When (c, c'))
  | BroadcastsTo _ -> None

(* recursion could make ever larger facts, like 2 * (2 * n) > 0 *)
let max_fact = 24

let rec size_of_constr (c : constr) : int =
  let rec size = function
    | Add (a, b) | Sub (a, b) | Mul (a, b) | Div (a, b) | Min (a, b) | Max (a, b)
      ->
        1 + size a + size b
    | _ -> 1
  in
  match c with
  | Eq (a, b) | Le (a, b) | Lt (a, b) -> size a + size b
  | When (c, c') -> size_of_constr c + size_of_constr c'
  | BroadcastsTo _ -> 2

(* a call returned, so it passed what it asserts: this fact *)
let keep_passed (inf : inference) ((_, c) as fact : Z3.Expr.expr * constr) :
    unit =
  if
    size_of_constr c <= max_fact
    && not (List.exists (fun (_, c') -> c' = c) inf.passed)
  then inf.passed <- inf.passed @ [ fact ]

let pass (c : constr) (mapping : mapping_type) : unit =
  Option.iter
    (fun inf -> Option.iter (keep_passed inf) (restate inf c mapping))
    !naming

(* the same for a fact with a condition that may hold or not. it's only used to
   tell this body's callers. so the solver isn't told the fact, which can make
   what follows much harder for it, but only that this point was passed, as a
   fact that's named after it *)
let pass_conditional (c : constr) (mapping : mapping_type) : unit =
  Option.iter
    (fun inf ->
      match restate inf c mapping with
      | Some (_, c) when size_of_constr c <= max_fact ->
          let marker =
            Z3.Boolean.mk_const_s Z3utils.ctx ("passed " ^ show_constr c)
          in
          Z3utils.add [ marker ];
          keep_passed inf (marker, c)
      | _ -> ())
    !naming

(* the body returns here: keep what's known to have passed *)
let returns () : unit =
  Option.iter
    (fun inf ->
      let holds = List.filter (fun (e, _) -> Z3utils.prove e) inf.passed in
      inf.returned <- (inf.path, List.map snd holds) :: inf.returned)
    !naming

(* a test and another that can't both have the result they have *)
let negates ((c, holds) : constr * bool) ((c', holds') : constr * bool) : bool =
  (c = c' && holds <> holds')
  || holds && holds'
     &&
     match (c, c') with
     | Lt (a, b), Le (b', a') | Le (b', a'), Lt (a, b) -> a = a' && b = b'
     | _ -> false

(* what holds after a call that went one of some ways, given the tests that
   lead to each and what holds after it: what they share, and what only some
   assert, if a test rules out the others *)
let common (ways : ((constr * bool) list * constr list) list) : constr list =
  let facts =
    List.concat_map
      (fun (path, cs) ->
        List.filter_map
          (fun fact ->
            let suffice tests =
              List.for_all
                (fun (others, cs) ->
                  List.mem fact cs
                  || List.exists (fun t -> List.exists (negates t) others) tests)
                ways
            in
            let tests = List.filter snd path in
            if not (suffice tests) then None
            else
              let needed =
                List.fold_left
                  (fun l t ->
                    let rest = List.filter (( <> ) t) l in
                    if suffice rest then rest else l)
                  tests tests
              in
              (* p if p says nothing *)
              if List.mem (fact, true) needed then None
              else
                Some (List.fold_right (fun (c, _) f -> When (c, f)) needed fact))
          cs)
      ways
  in
  List.fold_left (fun l c -> if List.mem c l then l else l @ [ c ]) [] facts

(* the ints in a return type, in order. IntExpr is one whose value was inferred *)
let rec int_results : typ -> typ list = function
  | (TypeInt | IntExpr _) as t -> [ t ]
  | TypeTuple ts -> List.concat_map int_results ts
  | _ -> []

(* a return type whose ints have these values, where they're known *)
let with_values (ret : typ) (values : entry option list) : typ =
  let left = ref values in
  let rec go = function
    | (TypeInt | IntExpr _) as t -> (
        match !left with
        | v :: rest ->
            left := rest;
            Option.fold ~none:t ~some:(fun e -> IntExpr e) v
        | [] -> t)
    | TypeTuple ts -> TypeTuple (List.map go ts)
    | t -> t
  in
  go ret

(* what held at every return, but for what the signature says. the solver only
   knows the latter by now. it isn't told a fact with a condition: see
   pass_conditional *)
let news (inf : inference) (sg : signature) : constr list =
  let fresh c =
    match List.find_opt (fun (_, c') -> c = c') inf.passed with
    | _ when match c with When _ -> true | _ -> false ->
        not (List.mem c sg.ensures)
    | Some (fact, _)
      when (not (List.mem c sg.ensures)) && not (Z3utils.prove fact) ->
        (* so that it's stated once *)
        Z3utils.add [ fact ];
        true
    | _ -> false
  in
  List.filter fresh (common inf.returned)

(* how far the last check_sig got: the index of the parameter that failed, the
   number of parameters if they all matched, or -1 for the wrong arity *)
let sig_progress = ref 0

let check_sig (sg : signature) (argtyps : arg list) : arg =
  check_signature sg;
  if List.length sg.params <> List.length argtyps then (
    sig_progress := -1;
    raise (TypeError "Incorrect number of arguments to function"))
  else
    let param_mapping =
      List.fold_left2
        (fun map (param_name, _) arg -> StringMap.add param_name arg map)
        StringMap.empty sg.params argtyps
    in

    List.iter
      (function
        | Dimensions l | Sizes l ->
            List.iter
              (fun d ->
                if not (Z3utils.is_list_var d) then Z3utils.assume_dim d)
              l
        | _ -> ())
      argtyps;

    (* the int arguments come from an instance, which satisfies it. it's
       about them alone, so the shapes being matched may rely on it *)
    assume_invariant sg (StringMap.empty, StringMap.empty, param_mapping);
    best_failure := None;
    reasons := [];
    current_params :=
      Array.of_list
        (List.map2
           (fun (name, typ) arg -> ("parameter " ^ name, typ, arg))
           sg.params argtyps);
    let final_mapping =
      check_app' sg.params argtyps
        (StringMap.empty, StringMap.empty, param_mapping)
    in
    match final_mapping with
    | None ->
        sig_progress :=
          Option.fold ~none:0 ~some:(fun f -> f.param_index) !best_failure;
        let message =
          match !best_failure with
          | Some f -> "Could not type check: " ^ f.message ()
          | None -> "Could not type check"
        in
        judge message;
        raise (TypeError message)
    | Some mapping ->
        sig_progress := List.length sg.params;
        (* a -1 in an argument's shape is determined by an equation the
           callee requires, e.g. reshape's prod(A) = prod(B) *)
        let pending =
          List.concat_map
            (function
              | Dimensions l | Sizes l ->
                  List.filter (fun d -> StringSet.mem d !pending_sizes) l
              | _ -> [])
            argtyps
        in
        if pending <> [] then begin
          List.iter
            (fun c ->
              match c with
              | Eq (e1, e2) -> (
                  match (expr_of_dim e1 mapping, expr_of_dim e2 mapping) with
                  | Ok l, Ok r ->
                      let unknown =
                        List.filter
                          (fun x ->
                            StringSet.mem x !pending_sizes
                            && (mentions x l || mentions x r))
                          pending
                      in
                      if List.length unknown > 1 then
                        raise (TypeError "only one size in a shape can be -1");
                      List.iter
                        (fun x ->
                          if StringSet.mem x !pending_sizes then
                            match (mentions x l, mentions x r) with
                            | false, true -> infer_size x l r
                            | true, false -> infer_size x r l
                            | _ -> ())
                        pending
                  | _ -> ())
              | BroadcastsTo (a, b) ->
                  (* in x.expand(-1, n), a -1 keeps x's dim *)
                  let _, spreads, _ = mapping in
                  let from_right x =
                    List.rev (Z3utils.expand (StringMap.find x spreads))
                  in
                  let rec keep l1 l2 =
                    match (l1, l2) with
                    | x :: _, _ when Z3utils.is_list_var x -> ()
                    | x :: l1, y :: l2 ->
                        if StringSet.mem y !pending_sizes then (
                          Z3utils.add
                            [
                              Z3.Boolean.mk_eq Z3utils.ctx (Z3utils.mk_int y)
                                (Z3utils.mk_int x);
                            ];
                          Z3utils.label_dim y (lazy (string_of_dim x));
                          pending_sizes := StringSet.remove y !pending_sizes);
                        keep l1 l2
                    | _ -> ()
                  in
                  keep (from_right a) (from_right b)
              | _ -> ())
            sg.requires;
          if List.exists (fun x -> StringSet.mem x !pending_sizes) pending then
            raise (TypeError "the size -1 can't be inferred here")
        end;
        (* a sign fact, like an inferred requires, may be inferred in turn;
           a relation must be proved, other than a % b == 0 and k <= x.size(i) *)
        let inferable = function
          | Le (Int (0 | 1), (Id _ | Index _)) | Lt (Int 0, (Id _ | Index _)) ->
              true
          | Le (Int (0 | 1), e) | Lt (Int 0, e) -> (
              (* or of arithmetic that's one name at this call, like
                 first * n + (1 - first) * m where first is 1 *)
              match expr_of_dim ~positive:Z3utils.prove e mapping with
              | Ok e ->
                  let e = Z3.Expr.simplify e None in
                  Z3.Expr.is_const e && not (Z3.Expr.is_numeral e)
              | Error _ -> false)
          | _ -> false
        in
        let divides = function
          | Eq (Mul (b, Div (a, b')), a') -> a = a' && b = b'
          | _ -> false
        in
        (* an int argument that a dim bounds, like topk's k *)
        let within = function
          | Le (Id x, Index _) -> List.mem_assoc x sg.params
          | _ -> false
        in
        (* and so may an inferred relation, e.g. t <= block_size *)
        let relates c =
          let names infer a b =
            let positive _ =
              true
              (* checked already *)
            in
            match
              (expr_of_dim ~positive a mapping, expr_of_dim ~positive b mapping)
            with
            | Ok ea, Ok eb -> (
                infer ea eb
                ||
                (* arithmetic on the arguments is named here if the body
                   doesn't compute it itself, e.g. start + n *)
                match (a, b) with
                | (Id _ | Int _), (Id _ | Int _) -> false
                | _ ->
                    let value x =
                      Result.to_option (expr_of_dim (Id x) mapping)
                    in
                    name_value value a (Some ea);
                    name_value value b (Some eb);
                    infer ea eb)
            | _ -> false
          in
          match c with
          | Le (a, b) -> names (prove_or_infer_le ~strict:false) a b
          | Lt (a, b) -> names (prove_or_infer_le ~strict:true) a b
          | Eq (Mul (b, Div (a, b')), a') when a = a' && b = b' ->
              names prove_or_infer_divides b a
          | _ -> false
        in
        (* a bound on a name that's 0 or 1 at this call is a sign fact too,
           e.g. multinomial's num_samples <= d for num_samples = 1 *)
        let lower_bound c =
          let is ks a =
            match expr_of_dim a mapping with
            | Ok a -> (
                match Z3utils.determined_int a with
                | Some k -> List.mem k ks
                | None -> false)
            | Error _ -> false
          in
          match c with
          | Le (a, (Id _ | Prod _)) -> is [ 0; 1 ] a
          | Lt (a, (Id _ | Prod _)) -> is [ 0 ] a
          | _ -> false
        in
        (* and a bound on a difference is a relation between what it's of:
           randint(n - k, ...) needs n - k >= 1, which is k < n *)
        let apart c e =
          let between least a b =
            match
              (expr_of_dim a mapping, expr_of_dim b mapping, !inference)
            with
            | Ok a, Ok b, Some inf -> (
                match (Z3utils.determined_int a, named inf b) with
                | Some k, Some (Sub (x, y), _)
                  when k + least = 0 || k + least = 1 -> (
                    match
                      (List.assoc_opt x inf.names, List.assoc_opt y inf.names)
                    with
                    | Some ex, Some ey ->
                        prove_or_infer_le ~strict:(k + least = 1) ey ex
                        && Z3utils.prove e
                    | _ -> false)
                | _ -> false)
            | _ -> false
          in
          match c with
          | Le (a, (Id _ as b)) -> between 0 a b
          | Lt (a, (Id _ as b)) -> between 1 a b
          | _ -> false
        in
        let by_factors = function
          | Eq (Mul (b, Div (a, _)), _) as c when divides c -> (
              match (expr_of_dim b mapping, expr_of_dim a mapping) with
              | Ok b, Ok a -> divides_factor b a
              | _ -> false)
          | _ -> false
        in
        List.iter
          (fun (c, inferred) ->
            let positive e =
              let e = Z3.Arithmetic.mk_gt Z3utils.ctx e (mk_int_numeral 0) in
              if inferred then prove_or_infer e else Z3utils.prove e
            in
            match constr_expr ~positive c mapping with
            | Ok _ when by_factors c -> ()
            | Ok e
              when (if inferable c then prove_or_infer else Z3utils.prove) e ->
                ()
            | Ok e when lower_bound c && prove_or_infer e -> ()
            | Ok e when apart c e -> ()
            | Ok _ when (inferred || divides c || within c) && relates c -> ()
            | Ok e ->
                raise
                  (TypeError
                     ("Precondition not provable: " ^ string_of_constr c mapping))
            | Error err -> raise (TypeError (show_dim_error err)))
          (List.map (fun c -> (c, false)) sg.requires
          @ List.map (fun c -> (c, true)) sg.inferred);

        let var_mapping, spread_mapping, param_mapping = mapping in
        let var_mapping =
          List.fold_left
            (fun m x ->
              (* the frontend's own names, like "count of mask", aren't
                 anything that a user may have *)
              let label = if String.contains x ' ' then x else "" in
              StringMap.add x (Z3utils.mk_int (Z3utils.fresh_dim ~label ())) m)
            var_mapping sg.exists
        in
        let mapping = (var_mapping, spread_mapping, param_mapping) in
        (* the caller can't name what the callee made *)
        let nameable c = not (List.exists (constr_mentions c) sg.exists) in
        let rec returned (c, whose) =
          match c with
          | When (c1, c2) -> (
              match constr_expr c1 mapping with
              | Ok e when Z3utils.at_once e -> returned (c2, whose)
              | Ok e when Z3utils.at_once (Z3.Boolean.mk_not Z3utils.ctx e) ->
                  ()
              | _ -> if nameable c then pass_conditional c mapping)
          | _ -> (
              match constr_expr c mapping with
              (* it holds if the call returns: what a constructor asserts *)
              | Ok e when refuted c e ->
                  raise
                    (TypeError
                       (Printf.sprintf "this call always fails: %s asserts %s"
                          whose
                          (string_of_constr c mapping)))
              | Ok e ->
                  if nameable c then pass c mapping;
                  assume_constr c e
              (* like an invariant, a fact with a quotient the caller can't
                 state is dropped, which only assumes less *)
              | Error (Bad_divisor _) -> ()
              | Error err -> raise (TypeError (show_dim_error err)))
        in
        List.iter returned
          (List.map (fun c -> (c, "it")) sg.ensures
          @ List.map (fun c -> (c, "what it calls")) sg.passes);

        let result = check_ret_type_with_mapping sg.ret mapping in
        (match (sg.ret, result) with
        | IntExpr e, SymInt v ->
            let value x = Result.to_option (expr_of_dim (Id x) mapping) in
            name_value value e (Some (Z3utils.mk_int v))
        | _ -> ());
        result

let sig_of_funtyp ((params, ret) : funtyp) : signature =
  {
    params;
    ret;
    requires = [];
    inferred = [];
    exists = [];
    ensures = [];
    passes = [];
    invariant = [];
  }

let check_app (f : funtyp) (argtyps : arg list) : arg =
  check_sig (sig_of_funtyp f) argtyps

(* the first overload whose signature accepts the arguments, like @overload *)
let check_overload_sigs (overloads : signature list) (argtyps : arg list) : arg
    =
  let rec go = function
    | [] -> []
    | sg :: rest -> (
        match attempt (fun () -> check_sig sg argtyps) with
        | res -> [ Ok res ]
        | exception TypeError msg ->
            (* before go rest, which overwrites it *)
            let progress = !sig_progress in
            Error (progress, msg) :: go rest)
  in
  (* prefer an overload that needs no inferred preconditions *)
  let attempts = without_inference (fun () -> go overloads) in
  let inferred =
    match List.rev attempts with
    (* but an int's value is worth some, e.g. n >= 1 for k // n *)
    | Ok Int :: _ when !inference <> None -> (
        match List.rev (go overloads) with
        | Ok _ :: _ as inferred -> List.rev inferred
        | _ -> attempts)
    | Ok _ :: _ -> attempts
    | _ when !inference <> None -> go overloads
    | _ -> attempts
  in
  match List.rev inferred with
  | Ok res :: _ ->
      Derivation.note (Over (List.length inferred - 1));
      res
  | _ ->
      (* list the overloads that matched the most parameters *)
      let errors =
        List.filter_map (function Error e -> Some e | Ok _ -> None) attempts
      in
      let best = List.fold_left (fun m (p, _) -> max m p) min_int errors in
      let hidden = List.length (List.filter (fun (p, _) -> p < best) errors) in
      let message =
        "No overload matches the arguments:"
        ^ String.concat ""
            (List.mapi
               (fun i (p, msg) ->
                 if p = best then
                   Printf.sprintf "\n  overload %d: %s" (i + 1) msg
                 else "")
               errors)
        ^
        if hidden = 0 then ""
        else
          Printf.sprintf
            "\n  (%d other overload%s failed at an earlier parameter)" hidden
            (if hidden = 1 then "" else "s")
      in
      reasons :=
        List.map
          (fun (_, m) ->
            Option.value ~default:Unsure (Hashtbl.find_opt judged m))
          errors;
      judge message;
      raise (TypeError message)

let check_overloads (overloads : funtyp list) (argtyps : arg list) : arg =
  check_overload_sigs (List.map sig_of_funtyp overloads) argtyps

(* a layer took args, so the sizes that it has are those of its input: its
   in_features is the last dim. of overloads, it's the one for that many dims *)
let note_needed (f : string) (sgs : signature list) (args : arg list) : unit =
  let is_layer =
    String.starts_with ~prefix:"torch.nn." f
    && List.exists
         (String.starts_with ~prefix:"forward")
         (String.split_on_char '.' f)
  in
  let pairs sg =
    let param_mapping =
      List.fold_left2
        (fun m (x, _) a -> StringMap.add x a m)
        StringMap.empty sg.params args
    in
    let size = function
      | Id x when List.mem_assoc x sg.params ->
          Result.to_option
            (expr_of_dim (Id x)
               (StringMap.empty, StringMap.empty, param_mapping))
      | _ -> None
    in
    let rec from_right entries dims =
      match (entries, dims) with
      | [], [] | [ Spread _ ], _ -> Some []
      | (Id _ as e) :: entries, d :: dims when not (Z3utils.is_list_var d) ->
          Option.map
            (fun rest ->
              match size e with
              | Some v -> (v, Z3utils.mk_int d) :: rest
              | None -> rest)
            (from_right entries dims)
      | _ -> None
    in
    let of_param (_, typ) arg =
      match (typ, arg) with
      | Nparray l, Dimensions d ->
          from_right (List.rev l) (List.rev (Z3utils.expand d))
      | _ -> Some []
    in
    let found = List.map2 of_param sg.params args in
    if List.mem None found then None
    else Some (List.concat_map Option.get found)
  in
  if is_layer then
    match
      List.filter_map pairs
        (List.filter (fun sg -> List.compare_lengths sg.params args = 0) sgs)
    with
    | [ found ] -> Z3utils.needed := found @ !Z3utils.needed
    | _ -> ()

(* an array whose shape is entirely unknown, e.g. the result of an unannotated
   library call (Any): a single list variable *)
let unknown_shape () : arg = Dimensions [ Z3utils.fresh_list ~label:"?" () ]

(* ---- function bodies ---- *)

(* a straight-line function body. values are arrays and ints, so a body is a
   sequence of calls to functions whose signatures are known *)
type term =
  | Var of string
  | Lit of int
  | Call of string * term list
  | Shape of term list
    (* ints used as a shape, e.g. reshape(x, (n, d)). a Splat's are spliced in,
       and so are those of an only item that's a shape: zeros(x.shape) *)
  | Splat of term (* *t in a Shape, where t is a shape or a tuple of ints *)
  | Opaque of string * string option * term
    (* an int computed from the term's value in a way that isn't modeled, like
       int(p * n), labeled by its source. an int's own value is kept. with a
       key, it's computed once: another Opaque of the same key is the same *)
  | Each of string option * string * term * term
    (* [e for i, x in enumerate(s)], or without i, for a shape s *)
  | Scalar (* a float, which broadcasts like a 0-d array *)
  | Tup of term list (* a tuple, e.g. return a, b *)
  | List of term list (* [a, b], a list of arrays of one shape *)
  | Append of term * term (* the list after xs.append(x) *)
  | Stacked of term
    (* a list's arrays as one array with a new first dim, which is also what
       its length, items and concatenation are found from *)
  | Slice of term * term item list
    (* x[start:stop:step, i, [j], ...]: each item takes one of x's leading
       dims, or several if it's a mask *)
  | If of cond * term * term
    (* a if c else b, where c is only known when it runs. each branch is
       checked given what its test says *)
[@@deriving show]

(* a test on values known when the body runs. a comparison of ints is a fact
   about them, and so is an int's truth; anything else, like a float's sign, is
   some unknown bool *)
and cond =
  | Cmp of comparison * term * term
  | Not of cond
  | And of cond list
  | Or of cond list
  | Truth of term (* an int is true unless it's 0 *)

and comparison = CmpLt | CmpLe | CmpEq

(* an item of an index, x[...] *)
and 'a item =
  | Range of 'a option * 'a option * 'a option
    (* start:stop:step, a dim of the positions in range *)
  | Point of 'a (* i, which drops the dim *)
  | Points of 'a list (* [i, j], a dim of as many positions *)
  | Ints of 'a (* an array of ints, whose dims replace the one it indexes *)
  | Mask of 'a
    (* an array of bools, which takes as many dims as it has: they're replaced
       by one, of the positions where it's true *)
  | NewAxis (* None, a new dim of size 1 *)
  | Rest (* ..., the dims the other items don't take *)
[@@deriving show]

type stmt =
  | Let of string * term (* y = f(x) *)
  | LetAnnot of string * typ * term (* y: T = f(x), checking the value is a T *)
  | Return of term
  | Unpack of string list * term (* a, b = f(x) *)
  | Assume of constr
    (* assert c: the rest of the body may assume c. its names are int locals *)
  | Assert of cond (* the same, for a test that isn't a constr *)
  | Must of cond * string
    (* the same, but it's this error if the condition can't hold, wherever
       that is. an Assert that can't hold may say that a branch isn't reached *)
  | Cond of cond * stmt list * stmt list * string list
    (* if c: ... else: ... for a test only known at run time. afterwards the
       names, which both branches have, are whichever the branch that ran
       leaves. a branch that returns or raises doesn't get there *)
  | Raise (* raise: this point isn't passed *)
  | Never of string
    (* this point isn't reached: if it may be, it's this error. a module's
       method is checked for each case of its settings, and one of them may
       come to something wrong that the settings rule out *)
  | Break of string list
  | Continue of string list
    (* nor is this one, in a loop: names are what its carried locals are called
       here, in order *)
  | Loop of (string * string) list * stmt list
    (* a body that runs any number of times, e.g. for layer in self.layers.
       each pair names a local before the body and after it; the body must
       leave it with the shape (or int value) it had before, the loop's
       invariant. afterwards the locals are as before the loop *)
  | For of string * term * term * (string * string) list * stmt list
    (* for x in range(start, stop). a local the body reassigns may also grow
       by the same amount each iteration, e.g. a sequence one token is
       appended to: after n iterations, a dim t is t + n *)
  | At of int * string * stmt (* a statement with its source line and text *)
[@@deriving show]

type callee = Sig of signature | Overloads of signature list
type fundef = { name : string; sg : signature; body : stmt list }

let rec string_of_term = function
  | Var x -> x
  | Lit i -> string_of_int i
  | Call (f, args) ->
      f ^ "(" ^ String.concat ", " (List.map string_of_term args) ^ ")"
  | Shape ts -> "(" ^ String.concat ", " (List.map string_of_term ts) ^ ")"
  | Splat t -> "*" ^ string_of_term t
  | Opaque (label, _, _) -> label
  | Each (_, x, s, t) ->
      "[" ^ string_of_term t ^ " for " ^ x ^ " in " ^ string_of_term s ^ "]"
  | Scalar -> "<float>"
  | Tup ts -> "(" ^ String.concat ", " (List.map string_of_term ts) ^ ")"
  | List ts -> "[" ^ String.concat ", " (List.map string_of_term ts) ^ "]"
  | Append (xs, x) -> string_of_term xs ^ ".append(" ^ string_of_term x ^ ")"
  | Stacked t -> string_of_term t
  | Slice (t, items) ->
      let part = function None -> "" | Some t -> string_of_term t in
      let item = function
        | Range (a, b, c) -> (
            part a ^ ":" ^ part b
            ^ match c with None -> "" | Some _ -> ":" ^ part c)
        | Point i -> string_of_term i
        | Points is ->
            "[" ^ String.concat ", " (List.map string_of_term is) ^ "]"
        | Ints i | Mask i -> string_of_term i
        | NewAxis -> "None"
        | Rest -> "..."
      in
      string_of_term t ^ "[" ^ String.concat ", " (List.map item items) ^ "]"
  | If (c, a, b) ->
      string_of_term a ^ " if " ^ string_of_cond c ^ " else " ^ string_of_term b

and string_of_cond = function
  | Cmp (op, a, b) ->
      let op = match op with CmpLt -> "<" | CmpLe -> "<=" | CmpEq -> "==" in
      string_of_term a ^ " " ^ op ^ " " ^ string_of_term b
  | Not c -> "not (" ^ string_of_cond c ^ ")"
  | And cs -> "(" ^ String.concat " and " (List.map string_of_cond cs) ^ ")"
  | Or cs -> "(" ^ String.concat " or " (List.map string_of_cond cs) ^ ")"
  | Truth t -> string_of_term t

let rec string_of_stmt = function
  | Let (x, t) -> x ^ " = " ^ string_of_term t
  | LetAnnot (x, typ, t) ->
      x ^ ": " ^ string_of_typ typ ^ " = " ^ string_of_term t
  | Return t -> "return " ^ string_of_term t
  | Unpack (xs, t) -> String.concat ", " xs ^ " = " ^ string_of_term t
  | Assume c -> "assert " ^ show_constr c
  | Assert c | Must (c, _) -> "assert " ^ string_of_cond c
  | Cond (c, _, _, _) -> "if " ^ string_of_cond c ^ ": ..."
  | Raise -> "raise"
  | Never _ -> "..."
  | Break _ -> "break"
  | Continue _ -> "continue"
  | Loop _ | For _ -> "for ..."
  | At (_, text, _) -> text

(* whether evaluating it needs no solver, so it's evaluated whatever an and or
   an or has tested before. proofs/Confirm/Elab.lean must agree *)
let rec total_term = function
  | Var _ | Lit _ | Scalar -> true
  | Tup l | Shape l -> List.for_all total_term l
  | _ -> false

let rec total_cond = function
  | Cmp (_, a, b) -> total_term a && total_term b
  | Not c -> total_cond c
  | And l | Or l -> List.for_all total_cond l
  | Truth t -> total_term t

(* an int's value as a solver term, if it's known *)
let int_value : arg -> Z3.Expr.expr option = function
  | LiteralInt i -> Some (mk_int_numeral i)
  | SymInt v -> Some (Z3utils.mk_int v)
  | _ -> None

(* assert again, for good, the facts inferred since inferred was saved: f ran
   in a scope that's gone, but what it inferred is a requires, which holds
   everywhere *)
let keep_inferred (saved : constr list) : unit =
  match !inference with
  | None -> ()
  | Some inf ->
      List.iter
        (fun c ->
          if not (List.mem c saved) then
            match
              List.find_opt
                (fun (_, c') -> c' = c)
                (inf.candidates @ inf.relations)
            with
            | Some (fact, _) -> Z3utils.add [ fact ]
            | None -> ())
        inf.inferred

let inferred_so_far () : constr list =
  match !inference with Some inf -> inf.inferred | None -> []

(* a fact inferred for the parameters, e.g. n >= 0 *)
let string_of_inferred = function
  | Le ((Int _ as k), x) -> string_of_entry x ^ " >= " ^ string_of_entry k
  | Lt ((Int _ as k), x) -> string_of_entry x ^ " > " ^ string_of_entry k
  | Le (x, y) -> string_of_entry x ^ " <= " ^ string_of_entry y
  | Lt (x, y) -> string_of_entry x ^ " < " ^ string_of_entry y
  | Eq (Mul (b, Div (a, b')), a') when a = a' && b = b' ->
      let atom = function
        | (Id _ | Int _) as e -> string_of_entry e
        | e -> "(" ^ string_of_entry e ^ ")"
      in
      atom a ^ " % " ^ atom b ^ " == 0"
  | c -> show_constr c

(* what a condition with this result says, as tests of names that a constr can
   state, and whether that's all that it says *)
let rec tests_of (c : cond) (holds : bool) : (constr * bool) list * bool =
  let rec entry : term -> entry option = function
    | Lit k -> Some (Int k)
    | Var x -> Some (Id x)
    | Call (f, [ a; b ]) -> (
        let both mk : entry option =
          match (entry a, entry b) with
          | Some a, Some b -> Some (mk a b)
          | _ -> None
        in
        match f with
        | "operator.add" -> both (fun a b -> Add (a, b))
        | "operator.sub" -> both (fun a b -> Sub (a, b))
        | "operator.mul" -> both (fun a b -> Mul (a, b))
        | _ -> None)
    | _ -> None
  in
  let test mk a b holds =
    match (entry a, entry b) with
    | Some a, Some b -> ([ (mk a b, holds) ], true)
    | _ -> ([], false)
  in
  let all l =
    List.fold_left
      (fun (ts, exact) c ->
        let ts', exact' = tests_of c holds in
        (ts @ ts', exact && exact'))
      ([], true) l
  in
  match (c, holds) with
  | Not c, _ -> tests_of c (not holds)
  | And l, true | Or l, false -> all l
  | Cmp (CmpLt, a, b), true | Cmp (CmpLe, b, a), false ->
      test (fun a b -> Lt (a, b)) a b true
  | Cmp (CmpLe, a, b), true | Cmp (CmpLt, b, a), false ->
      test (fun a b -> Le (a, b)) a b true
  | Cmp (CmpEq, a, b), _ -> test (fun a b -> Eq (a, b)) a b holds
  | Truth a, _ -> test (fun a b -> Eq (a, b)) a (Lit 0) (not holds)
  | _ -> ([], false)

(* the same about the names of the signature, for the locals here *)
let path_of (inf : inference) (locals : arg StringMap.t) (c : cond)
    (holds : bool) : (constr * bool) list * bool =
  let ts, exact = tests_of c holds in
  let mapping = (StringMap.empty, StringMap.empty, locals) in
  let ts' =
    List.filter_map
      (fun (c, holds) ->
        match restate inf c mapping with
        | Some (_, c) -> Some (c, holds)
        | None | (exception TypeError _) -> None)
      ts
  in
  (ts', exact && List.compare_lengths ts ts' = 0)

(* f, for a branch where the test c, which has this result, is e. what's
   asserted in it is so afterwards if the result is the same: returns () checks
   that it is *)
let on_path (locals : arg StringMap.t) (c : cond) (holds : bool)
    (e : Z3.Expr.expr) (f : unit -> 'a) : 'a =
  match !naming with
  | None -> f ()
  | Some inf ->
      let path = inf.path and passed = inf.passed in
      let tests, exact = path_of inf locals c holds in
      inf.path <- path @ tests;
      Fun.protect f ~finally:(fun () ->
          let here =
            List.filter (fun fact -> not (List.memq fact passed)) inf.passed
          in
          inf.path <- path;
          if exact && List.for_all snd tests then
            List.iter
              (fun (e', fact) ->
                keep_passed inf
                  ( Z3.Boolean.mk_implies Z3utils.ctx e e',
                    List.fold_right (fun (c, _) f -> When (c, f)) tests fact ))
              here)

(* the rest of the statements only run if the test has this result *)
let went (locals : arg StringMap.t) (c : cond) (holds : bool) : unit =
  Option.iter
    (fun inf -> inf.path <- inf.path @ fst (path_of inf locals c holds))
    !naming

(* the code being checked can't run, whatever it's given *)
exception Unreachable

let satisfiable () : bool = Z3utils.check [] <> Z3.Solver.UNSATISFIABLE

(* a value with its list variables' unfoldings written out *)
let rec expand_arg : arg -> arg = function
  | Dimensions l -> Dimensions (Z3utils.expand l)
  | Sizes l -> Sizes (Z3utils.expand l)
  | Tuple l -> Tuple (List.map expand_arg l)
  | Maybe v -> Maybe (expand_arg v)
  | Arrays l -> Arrays (Option.map Z3utils.expand l)
  | v -> v

(* run f where c holds, e.g. a branch of a conditional. None if c can't hold,
   so f never runs. what f asserted is about the values it made, or holds
   because it ran, so it's kept as an implication: if c, then it. expand
   writes out the unfoldings in f's result, which don't outlive it *)
let given ~(expand : 'a -> 'a) (c : Z3.Expr.expr) (f : unit -> 'a) : 'a option =
  let solver = Z3utils.solver in
  let level = Z3.Solver.get_num_scopes solver in
  let unfoldings = !Z3utils.unfoldings and inferred = inferred_so_far () in
  let leave () =
    Z3utils.pop (Z3.Solver.get_num_scopes solver - level);
    Z3utils.unfoldings := unfoldings
  in
  Z3utils.push ();
  Z3utils.add [ c ];
  if not (satisfiable ()) then (
    leave ();
    None)
  else
    let before = List.length (Z3.Solver.get_assertions solver) in
    match expand (f ()) with
    | exception e ->
        leave ();
        raise e
    | v ->
        let _, added = Utils.take_n (Z3.Solver.get_assertions solver) before in
        leave ();
        Z3utils.add (List.map (Z3.Boolean.mk_implies Z3utils.ctx c) added);
        keep_inferred inferred;
        Some v

(* a if c else b: dims and ints that aren't equal are whichever c picks *)
let rec merge (c : Z3.Expr.expr) (a : arg) (b : arg) : arg =
  match (a, b) with
  | Sizes l1, Sizes l2 -> (
      match merge c (Dimensions l1) (Dimensions l2) with
      | Dimensions l -> Sizes l
      | v -> v)
  | Arrays None, Arrays None -> a
  | Arrays None, Arrays (Some (_ :: l)) ->
      merge c (Arrays (Some (Z3utils.add_to_solver (mk_int_numeral 0) :: l))) b
  | Arrays (Some (_ :: l)), Arrays None ->
      merge c a (Arrays (Some (Z3utils.add_to_solver (mk_int_numeral 0) :: l)))
  | Arrays (Some l1), Arrays (Some l2) -> (
      match merge c (Dimensions l1) (Dimensions l2) with
      | Dimensions l -> Arrays (Some l)
      | v -> v)
  | _ -> merge_values c a b

and merge_values (c : Z3.Expr.expr) (a : arg) (b : arg) : arg =
  let pick x y = Z3.Boolean.mk_ite Z3utils.ctx c x y in
  (* x's value, if it's also right where the branch that gives y is taken: t + pad
     if pad > 0 else t is t + pad. only x's branch defines x, so it's written
     out *)
  let covers elsewhere x y =
    let ctx = Z3utils.ctx in
    let x = Z3utils.written_out x in
    if
      Z3utils.prove
        (Z3.Boolean.mk_implies ctx elsewhere (Z3.Boolean.mk_eq ctx x y))
    then Some x
    else None
  in
  let mismatch () =
    raise
      (TypeError
         ("the branches of a conditional have different shapes: "
        ^ string_of_arg a ^ " and " ^ string_of_arg b))
  in
  match (a, b) with
  | Dimensions l1, Dimensions l2 ->
      let l1 = Z3utils.expand l1 and l2 = Z3utils.expand l2 in
      if List.length l1 <> List.length l2 then mismatch ();
      Dimensions
        (List.map2
           (fun x y ->
             if x = y then x
             else if Z3utils.is_list_var x || Z3utils.is_list_var y then
               mismatch ()
             else
               let ex = Z3utils.mk_int x and ey = Z3utils.mk_int y in
               if Z3utils.prove_int_eq ex ey then x
               else
                 let one =
                   match covers (Z3.Boolean.mk_not Z3utils.ctx c) ex ey with
                   | None -> covers c ey ex
                   | one -> one
                 in
                 let d =
                   Z3utils.add_to_solver
                     (Option.value ~default:(pick ex ey) one)
                 in
                 Z3utils.label_dim d
                   (lazy
                     (match one with
                     | Some e -> string_of_expr e
                     | None when string_of_dim x = string_of_dim y ->
                         string_of_dim x
                     | None -> string_of_expr (pick ex ey)));
                 d)
           l1 l2)
  | Tuple [], Tuple [] -> a
  | (Maybe a | a), Tuple [] | Tuple [], (Maybe a | a) -> Maybe a
  | Tuple l1, Tuple l2 when List.length l1 = List.length l2 ->
      Tuple (List.map2 (merge c) l1 l2)
  | Maybe a, Maybe b | Maybe a, b | a, Maybe b -> Maybe (merge c a b)
  (* an int broadcasts like a 0-d array, so either is a 0-d array *)
  | Dimensions [], (Int | SymInt _ | LiteralInt _)
  | (Int | SymInt _ | LiteralInt _), Dimensions [] ->
      Dimensions []
  | (Int | SymInt _ | LiteralInt _), (Int | SymInt _ | LiteralInt _) -> (
      match (int_value a, int_value b) with
      | Some x, Some y when Z3utils.prove_int_eq x y -> a
      | Some x, Some y ->
          let v = Z3utils.mk_string () in
          Z3utils.add
            [ Z3.Boolean.mk_eq Z3utils.ctx (Z3utils.mk_int v) (pick x y) ];
          Z3utils.label_dim v (lazy (string_of_expr (pick x y)));
          SymInt v
      | _ -> Int)
  | _ -> mismatch ()

(* whether after is provably the same shape or int as before: a loop
   invariant. an int with no known value is still one afterwards *)
let rec same_value (before : arg) (after : arg) : bool =
  match (before, after) with
  | Dimensions l1, Dimensions l2 ->
      let l1 = Z3utils.expand l1 and l2 = Z3utils.expand l2 in
      List.length l1 = List.length l2
      && List.for_all2
           (fun a b ->
             match (Z3utils.is_list_var a, Z3utils.is_list_var b) with
             | true, true -> a = b
             | false, false ->
                 Z3utils.prove_int_eq (Z3utils.mk_int a) (Z3utils.mk_int b)
             | _ -> false)
           l1 l2
  | Int, (Int | SymInt _ | LiteralInt _) -> true
  | Sizes a, Sizes b | Arrays (Some a), Arrays (Some b) ->
      same_value (Dimensions a) (Dimensions b)
  | Arrays None, Arrays None -> true
  | Tuple a, Tuple b ->
      List.length a = List.length b && List.for_all2 same_value a b
  | Maybe a, Maybe b -> same_value a b
  | _ -> (
      match (int_value before, int_value after) with
      | Some a, Some b -> Z3utils.prove_int_eq a b
      | _ -> false)

(* a loop changes the int of this name by a different amount each time *)
exception Irregular of string * string

(* how a dim or an int compares with what it was: the same, larger, at least
   as large, or neither is known *)
type change = Same | Larger | Grew | Changed

(* what's known of both of two *)
let either (a : change) (b : change) : change =
  match (a, b) with
  | _ when a = b -> a
  | Changed, _ | _, Changed -> Changed
  | _ -> Grew

(* how each of a value's dims and ints compares, in order. None if it's
   another kind of value, or has another number of dims. there's one mark for
   each of before's entries as it's written: more may be known here, e.g. that
   *S is empty, but the marks of every way out of a loop must line up *)
let rec differences (before : arg) (now : arg) : change list option =
  match (before, now) with
  | Arrays None, Arrays None -> Some []
  | Dimensions l1, Dimensions l2
  | Sizes l1, Sizes l2
  | Arrays (Some l1), Arrays (Some l2) ->
      let differs a b =
        if Z3utils.is_list_var a || Z3utils.is_list_var b then
          if a = b then Some Same else None
        else
          let a = Z3utils.mk_int a and b = Z3utils.mk_int b in
          Some
            (let ctx = Z3utils.ctx in
             if Z3utils.prove_int_eq a b then Same
             else if Z3utils.prove (Z3.Arithmetic.mk_lt ctx a b) then Larger
             else if Z3utils.prove (Z3.Arithmetic.mk_le ctx a b) then Grew
             else Changed)
      in
      (* what an entry is known to be here, against as many of now's *)
      let rec go marks l1 now =
        match l1 with
        | [] -> if now = [] then Some (List.rev marks) else None
        | d :: l1 -> (
            let ds = Z3utils.expand [ d ] in
            let k = List.length ds in
            if List.length now < k then None
            else
              let these = List.filteri (fun i _ -> i < k) now
              and rest = List.filteri (fun i _ -> i >= k) now in
              match List.map2 differs ds these with
              | [ Some m ] when not (Z3utils.is_list_var d) ->
                  go (m :: marks) l1 rest
              | ms when List.for_all (( = ) (Some Same)) ms ->
                  go (Same :: marks) l1 rest
              | _ -> None)
      in
      go [] l1 (Z3utils.expand l2)
  | Tuple l1, Tuple l2 when List.length l1 = List.length l2 ->
      let ds = List.map2 differences l1 l2 in
      if List.mem None ds then None else Some (List.concat_map Option.get ds)
  | Maybe a, Maybe b -> differences a b
  | (Int | SymInt _ | LiteralInt _), (Int | SymInt _ | LiteralInt _) ->
      Some [ (if same_value before now then Same else Changed) ]
  | _ -> None

(* the value, not knowing the dims and ints that differences marked. a mark
   other than Same is only ever a dim's: *S either stays or is an error *)
let loosen (v : arg) (marks : change list) : arg =
  let marks = ref marks in
  let marked () =
    match !marks with
    | m :: rest ->
        marks := rest;
        m
    | [] -> Same
  in
  let dim d =
    match marked () with
    | Same -> d
    | m ->
        let d' = Z3utils.fresh_dim ~label:"?" () in
        let ctx = Z3utils.ctx in
        let was = Z3utils.mk_int d and is = Z3utils.mk_int d' in
        (match m with
        | Larger -> Z3utils.add [ Z3.Arithmetic.mk_lt ctx was is ]
        | Grew -> Z3utils.add [ Z3.Arithmetic.mk_le ctx was is ]
        | Same | Changed -> ());
        d'
  in
  let rec go = function
    | Dimensions l -> Dimensions (List.map dim l)
    | Sizes l -> Sizes (List.map dim l)
    | Arrays l -> Arrays (Option.map (List.map dim) l)
    | Tuple l -> Tuple (List.map go l)
    | Maybe v -> Maybe (go v)
    | (Int | SymInt _ | LiteralInt _) as v ->
        if marked () = Same then v else Int
  in
  go v

(* whether a loop's body can break out of it, or skip to its next iteration *)
let rec leaves (stmts : stmt list) : bool =
  List.exists
    (function
      | Break _ | Continue _ -> true
      | At (_, _, s) -> leaves [ s ]
      | Cond (_, a, b, _) -> leaves a || leaves b
      | _ -> false)
    stmts

(* a dimension equal to an int used as a shape entry *)
let dim_of_int (v : arg) : string =
  let prove_or_infer_nonneg e =
    prove_or_infer (Z3.Arithmetic.mk_ge Z3utils.ctx e (mk_int_numeral 0))
  in
  match v with
  | LiteralInt i when i >= 0 -> Z3utils.add_to_solver (mk_int_numeral i)
  | LiteralInt i ->
      raise (TypeError ("shape entry " ^ string_of_int i ^ " is negative"))
  | SymInt v when prove_or_infer_nonneg (Z3utils.mk_int v) ->
      Z3utils.add_to_solver (Z3utils.mk_int v)
  | SymInt v ->
      raise
        (TypeError
           ("shape entry "
           ^ string_of_expr (Z3utils.mk_int v)
           ^ " may be negative"))
  | Int ->
      raise (TypeError "a shape entry may be negative: its value isn't known")
  | Dimensions _ | Sizes _ | Tuple _ | Maybe _ | Arrays _ ->
      raise (TypeError ("expected an int in a shape, got " ^ string_of_arg v))

(* the dims of ints used as a shape. a -1 is one that a callee's requires
   determine (see check_sig) *)
let dims_of_shape (vs : arg list) : string list =
  List.map
    (function
      | LiteralInt -1 ->
          let d = Z3utils.fresh_dim ~label:"-1" () in
          pending_sizes := StringSet.add d !pending_sizes;
          d
      | v -> dim_of_int v)
    vs

(* a fresh int equal to e; unlike a dimension it may be negative *)
let define_int ?(label = "") (e : Z3.Expr.expr) : string =
  let name = Z3utils.mk_string () in
  Z3utils.add [ Z3.Boolean.mk_eq Z3utils.ctx (Z3utils.mk_int name) e ];
  if label <> "" then Z3utils.label_dim name (lazy label);
  name

(* a value that the code has where this is called, so its dims are natural *)
let rec assume_sizes : arg -> unit = function
  | Dimensions l | Sizes l | Arrays (Some l) ->
      List.iter
        (fun d -> if not (Z3utils.is_list_var d) then Z3utils.assume_dim d)
        l
  | Tuple l -> List.iter assume_sizes l
  | Arrays None | Maybe _ | Int | SymInt _ | LiteralInt _ -> ()

(* a loop's carried value at the start of iteration i, given its value before
   the loop and after one iteration: dims and ints that changed grow by the
   same amount each time, a constant or one of amounts (terms from before the
   loop). it's a guess, which checking iteration i proves. until then nothing
   is known of its dims, not even that they're natural (see assume_sizes) *)
let rec growth (amounts : Z3.Expr.expr list) (before : arg) (after : arg) :
    (Z3.Expr.expr -> arg) option =
  let ctx = Z3utils.ctx in
  let grows x y =
    let x =
      match Z3utils.determined_int x with
      | Some k -> mk_int_numeral k
      | None -> x
    in
    let step = Z3.Arithmetic.mk_sub ctx [ y; x ] in
    let amount =
      match Z3utils.determined_int step with
      | Some k -> Some (mk_int_numeral k)
      | None -> List.find_opt (Z3utils.prove_int_eq step) amounts
    in
    Option.map
      (fun k i ->
        Z3.Expr.simplify
          (Z3.Arithmetic.mk_add ctx [ x; Z3.Arithmetic.mk_mul ctx [ i; k ] ])
          None)
      amount
  in
  let all fs =
    if List.for_all Option.is_some fs then Some (List.map Option.get fs)
    else None
  in
  match (before, after) with
  | _ when same_value before after -> Some (fun _ -> before)
  | Dimensions l1, Dimensions l2 ->
      let l1 = Z3utils.expand l1 and l2 = Z3utils.expand l2 in
      if List.length l1 <> List.length l2 then None
      else
        let dim x y =
          if x = y then Some (fun _ -> x)
          else if Z3utils.is_list_var x || Z3utils.is_list_var y then None
          else
            Option.map
              (fun f i ->
                let e = f i in
                let d = Z3utils.possible_dim e in
                if not (Hashtbl.mem Z3utils.dim_labels d) then
                  Z3utils.label_dim d (lazy (string_of_expr e));
                d)
              (grows (Z3utils.mk_int x) (Z3utils.mk_int y))
        in
        Option.map
          (fun fs i -> Dimensions (List.map (fun f -> f i) fs))
          (all (List.map2 dim l1 l2))
  | Arrays (Some l1), Arrays (Some l2) ->
      Option.map
        (fun f i -> match f i with Dimensions l -> Arrays (Some l) | v -> v)
        (growth amounts (Dimensions l1) (Dimensions l2))
  | Tuple l1, Tuple l2 when List.length l1 = List.length l2 ->
      Option.map
        (fun fs i -> Tuple (List.map (fun f -> f i) fs))
        (all (List.map2 (growth amounts) l1 l2))
  | _ -> (
      match (int_value before, int_value after) with
      | Some x, Some y ->
          Option.map
            (fun f i ->
              let e = f i in
              let v = define_int e in
              Z3utils.label_dim v (lazy (string_of_expr e));
              SymInt v)
            (grows x y)
      | _ -> None)

(* the change that growth finds, for the derivation. origins says where each
   of amounts is from *)
let rec change_of amounts (origins : Derivation.amount list) (before : arg)
    (after : arg) : Derivation.change =
  let grows x y : Derivation.amount =
    let step = Z3.Arithmetic.mk_sub Z3utils.ctx [ y; x ] in
    match Z3utils.determined_int step with
    | Some k -> By k
    | None ->
        Option.fold ~none:(Derivation.By 0) ~some:snd
          (List.find_opt
             (fun (a, _) -> Z3utils.prove_int_eq step a)
             (List.combine amounts origins))
  in
  match (before, after) with
  | _ when same_value before after -> Keep
  | Dimensions l1, Dimensions l2 | Arrays (Some l1), Arrays (Some l2) ->
      Dims
        (List.map2
           (fun x y : Derivation.amount ->
             if x = y then By 0 else grows (Z3utils.mk_int x) (Z3utils.mk_int y))
           (Z3utils.expand l1) (Z3utils.expand l2))
  | Tuple l1, Tuple l2 -> Items (List.map2 (change_of amounts origins) l1 l2)
  | _ -> (
      match (int_value before, int_value after) with
      | Some x, Some y -> Grows (grows x y)
      | _ -> Keep)

(* the list xs once x is appended to it *)
let append_array (xs : arg) (x : arg) : arg =
  let dims =
    match x with
    | Dimensions l -> Z3utils.expand l
    | v ->
        raise
          (TypeError
             ("only an array can be in a list here, and this is "
            ^ string_of_arg v))
  in
  match xs with
  | Arrays None ->
      Arrays (Some (Z3utils.add_to_solver (mk_int_numeral 1) :: dims))
  | Arrays (Some (n :: l)) ->
      if not (same_value (Dimensions l) x) then
        raise
          (TypeError
             (Printf.sprintf
                "a list's arrays must all have the same shape: it has arrays \
                 of shape %s, and this is %s"
                (string_of_dims l) (string_of_arg x)));
      let e =
        Z3.Expr.simplify
          (Z3.Arithmetic.mk_add Z3utils.ctx
             [ Z3utils.mk_int n; mk_int_numeral 1 ])
          None
      in
      let d = Z3utils.add_to_solver e in
      if not (Hashtbl.mem Z3utils.dim_labels d) then
        Z3utils.label_dim d (lazy (string_of_expr e));
      Arrays (Some (d :: l))
  | v -> raise (TypeError ("can't append to " ^ string_of_arg v))

(* an int found since only n names were made, as arithmetic on those before
   it, or on amounts. it's None if it isn't known to be any *)
let rec outward (n : int) (amounts : Z3.Expr.expr list) (e : Z3.Expr.expr) :
    Z3.Expr.expr option =
  match Z3utils.determined_int e with
  | Some k -> Some (mk_int_numeral k)
  | None when Z3.Expr.is_const e -> (
      let name = Z3.Expr.to_string e in
      if not (Z3utils.made_after n name) then Some e
      else
        match List.find_opt (Z3utils.prove_int_eq e) amounts with
        | Some a -> Some a
        | None ->
            Option.bind
              (Hashtbl.find_opt Z3utils.definitions name)
              (outward n amounts))
  | None ->
      let args = List.map (outward n amounts) (Z3.Expr.get_args e) in
      if List.mem None args then None
      else
        Some
          (Z3.Expr.mk_app Z3utils.ctx (Z3.Expr.get_func_decl e)
             (List.map Option.get args))

(* an item of a shape as an int. a -1 is still one: only the shape it's
   passed as gives it a size *)
let int_of_size (d : string) : arg =
  if StringSet.mem d !pending_sizes then LiteralInt (-1) else SymInt d

(* a shape's dims as ints, e.g. to unpack it, if their number is known *)
let ints_of_sizes (l : string list) : arg list option =
  let l = Z3utils.expand l in
  if List.exists Z3utils.is_list_var l then None
  else Some (List.map int_of_size l)

(* e, written out, over the signature's names: [n + n * ((h - 1) // n)] *)
let stated (inf : inference) (e : Z3.Expr.expr) : entry option =
  let ( let* ) = Option.bind in
  let rec go e : entry option =
    let args = Z3.Expr.get_args e in
    if Z3.Arithmetic.is_int_numeral e then
      Option.map
        (fun k : entry -> Int k)
        (int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string e))
    else if Z3.Expr.is_const e then
      List.find_map
        (function (Id _ as x), v when Z3.Expr.equal v e -> Some x | _ -> None)
        inf.names
    else if Z3.Arithmetic.is_add e then
      fold
        (fun a b : entry ->
          match b with
          | Mul (Int k, b) when k < 0 ->
              Sub (a, if k = -1 then b else Mul (Int (-k), b))
          | Int k when k < 0 -> Sub (a, Int (-k))
          | b -> Add (a, b))
        (* one with no minus goes first *)
        (List.stable_sort
           (fun a b -> compare (negative a) (negative b))
           (List.filter (fun a -> not (Z3.Arithmetic.is_int_numeral a)) args
           @ List.filter Z3.Arithmetic.is_int_numeral args))
    else if Z3.Arithmetic.is_mul e then fold (fun a b -> Mul (a, b)) args
    else if Z3.Arithmetic.is_idiv e then fold (fun a b -> Div (a, b)) args
    else None
  and fold mk = function
    | [] -> None
    | a :: rest ->
        List.fold_left
          (fun acc b ->
            let* acc = acc in
            let* b = go b in
            Some (mk acc b))
          (go a) rest
  in
  go (Z3utils.multiplied_out e)

(* the body returns v here: callers may know its ints by what they are of the
   parameters, e.g. ((h - 1) // n + 1) * n, if each return gives the same. the
   body is then checked again for returning that *)
let returned_ints (ret : typ) (v : arg) : unit =
  let rec ints ret v =
    match (ret, v) with
    | (TypeInt | IntExpr _), LiteralInt i -> [ Some (mk_int_numeral i) ]
    | (TypeInt | IntExpr _), SymInt x -> [ Some (Z3utils.mk_int x) ]
    | TypeTuple ts, Tuple vs when List.compare_lengths ts vs = 0 ->
        List.concat (List.map2 ints ts vs)
    | TypeTuple _, Sizes l when Option.is_some (ints_of_sizes l) ->
        ints ret (Tuple (Option.get (ints_of_sizes l)))
    | _ -> List.map (fun _ -> None) (int_results ret)
  in
  Option.iter
    (fun inf ->
      let types = int_results ret and now = ints ret v in
      let first typ now =
        match (typ, now) with
        | _, None -> None
        | IntExpr e, Some v -> Some (e, v) (* it's been checked *)
        | _, Some v -> (
            match stated inf v with
            | Some e -> Some (e, Z3utils.multiplied_out v)
            | None -> named inf v)
      in
      let same typ (before, now) =
        match (typ, before, now) with
        | IntExpr _, _, _ -> before
        | _, Some (_, v), Some v' when Z3utils.prove_int_eq v v' -> before
        | _ -> None
      in
      inf.values <-
        Some
          (match inf.values with
          | None -> List.map2 first types now
          | Some before -> List.map2 same types (List.combine before now)))
    !naming

(* a shape's dims from start to stop, x.shape[:-1]. an index is a known int,
   on a side of any list variable that makes its position known *)
let slice_sizes (l : string list)
    ((start, stop, step) : arg option * arg option * arg option) : string list =
  let l = Z3utils.expand l in
  let len = List.length l in
  let known = not (List.exists Z3utils.is_list_var l) in
  let fail () =
    raise
      (TypeError
         ("can't slice shape " ^ string_of_dims l
        ^ " here: the position isn't known"))
  in
  let position default = function
    | None -> default
    | Some v -> (
        match Option.bind (int_value v) Z3utils.determined_int with
        | None -> fail ()
        | Some i ->
            let p = if i < 0 then len + i else i in
            if known then max 0 (min len p)
            else if
              p < 0 || p > len
              || List.exists Z3utils.is_list_var
                   (let front, back = Utils.take_n l p in
                    if i < 0 then back else front)
            then fail ()
            else p)
  in
  (match step with
  | None | Some (LiteralInt 1) -> ()
  | Some _ -> raise (TypeError "a shape's slice can't have a step"));
  let a = position 0 start and b = position len stop in
  if a >= b then [] else fst (Utils.take_n (snd (Utils.take_n l a)) (b - a))

(* x.shape[i], one of the dims as an int *)
let index_sizes (l : string list) (i : arg) : arg =
  let l = Z3utils.expand l in
  match Option.bind (int_value i) Z3utils.determined_int with
  | None -> raise (TypeError "an index into a shape must be a known int")
  | Some k -> (
      match resolve_index l k with
      | Some p when not (Z3utils.is_list_var (List.nth l p)) ->
          int_of_size (List.nth l p)
      | _ ->
          raise
            (TypeError
               (Printf.sprintf
                  "index %d is out of range or unknown for shape %s" k
                  (string_of_dims l))))

let rec has_ite (e : Z3.Expr.expr) : bool =
  Z3.Boolean.is_ite e || List.exists has_ite (Z3.Expr.get_args e)

(* the length of dim[start:stop:step], as Python computes it: a negative
   bound counts from the end, bounds are clamped to [0, dim], and the length
   is ceil((stop - start) / step), or 0 if stop <= start. torch only allows a
   positive step. each case the solver decides is taken, so the length is
   plain arithmetic when the bounds are known to be in range. an int of
   unknown value gives a length of at most dim *)
let slice_dim (dim : string)
    ((start, stop, step) : arg option * arg option * arg option) : string =
  let open Z3.Arithmetic in
  let ctx = Z3utils.ctx and n = Z3utils.mk_int dim in
  let zero = mk_int_numeral 0 in
  let int_expr what = function
    | LiteralInt i -> Some (mk_int_numeral i)
    | SymInt v -> Some (Z3utils.mk_int v)
    | Int -> None
    | v ->
        raise
          (TypeError
             (Printf.sprintf "a slice's %s must be an int, got %s" what
                (string_of_arg v)))
  in
  (* if c then a else b, deciding c when the solver can *)
  let ite c a b =
    if Z3utils.prove c then a
    else if Z3utils.prove (Z3.Boolean.mk_not ctx c) then b
    else Z3.Boolean.mk_ite ctx c a b
  in
  let bound what default = function
    | None -> Some default
    | Some v ->
        Option.map
          (fun x ->
            let x = ite (mk_lt ctx x zero) (mk_add ctx [ x; n ]) x in
            ite (mk_lt ctx x zero) zero (ite (mk_gt ctx x n) n x))
          (int_expr what v)
  in
  let text = function
    | None | Some Int -> ""
    | Some (LiteralInt i) -> string_of_int i
    | Some (SymInt v) -> string_of_dim v
    | Some v -> string_of_arg v
  in
  let label =
    string_of_dim dim ^ "[" ^ text start ^ ":" ^ text stop
    ^ (match step with None -> "" | Some _ -> ":" ^ text step)
    ^ "]"
  in
  let step =
    match step with
    | None -> Some (mk_int_numeral 1)
    | Some v -> (
        match int_expr "step" v with
        | Some k when Z3utils.prove (mk_ge ctx k (mk_int_numeral 1)) -> Some k
        | _ ->
            raise
              (TypeError
                 ("a slice's step must be positive, got " ^ string_of_arg v)))
  in
  (* bounds that don't count from the end, and a stop within the dim, make the
     length plain arithmetic. when that isn't known, the body may need it, as
     requires *)
  let offer_nonneg x =
    match facts_for (mk_ge ctx x zero) with
    | Some facts ->
        List.iter (fun f -> offer (Some f)) facts;
        true
    | None -> false
  in
  let bound_expr what b = Option.bind b (int_expr what) in
  Option.iter (fun x -> ignore (offer_nonneg x)) (bound_expr "start" start);
  (* x[i : i + k] has k entries if k >= 0. in a loop that's needed at once: a
     list of such slices is only known to have items of one shape if the length
     doesn't depend on i, and nothing fails until the next is appended *)
  (match (!inference, bound_expr "start" start, bound_expr "stop" stop) with
  | Some { bounds = _ :: _; _ }, Some a, Some b
    when Z3utils.determined_int a = None ->
      ignore (prove_or_infer (mk_ge ctx b a))
  | _ -> ());
  (match bound_expr "stop" stop with
  | Some x when offer_nonneg x && not (Z3utils.prove (mk_le ctx x n)) ->
      offer (relation ~strict:false x n)
  | _ -> ());
  match (bound "start" zero start, bound "stop" n stop, step) with
  | Some a, Some b, Some k ->
      let len =
        ite (mk_ge ctx b a)
          (mk_div ctx
             (mk_sub ctx [ mk_add ctx [ b; k ]; a; mk_int_numeral 1 ])
             k)
          zero
      in
      let len = Z3.Expr.simplify len None in
      let d = Z3utils.add_to_solver len in
      (* named by its value when that's arithmetic, e.g. d // 2 *)
      if not (Hashtbl.mem Z3utils.dim_labels d) then
        Z3utils.label_dim d
          (lazy (if has_ite len then label else string_of_expr len));
      d
  | _ ->
      let d = Z3utils.fresh_dim ~label () in
      Z3utils.add [ mk_le ctx (Z3utils.mk_int d) n ];
      d

(* an index into dim, which must be in [-dim, dim), as torch raises an
   IndexError otherwise. a size fact may be inferred, e.g. n >= 1 for -1 *)
let check_index (dim : string) (i : arg) : unit =
  let open Z3.Arithmetic in
  let ctx = Z3utils.ctx and n = Z3utils.mk_int dim in
  let within e =
    Z3.Boolean.mk_and ctx [ mk_le ctx (mk_unary_minus ctx n) e; mk_lt ctx e n ]
  in
  let ok =
    match i with
    | LiteralInt k -> prove_or_infer (within (mk_int_numeral k))
    | SymInt v -> prove_or_infer (within (Z3utils.mk_int v))
    | Int -> false
    | Dimensions _ as v ->
        raise
          (TypeError
             ("an index must be an int, or an array that's known to hold ints \
               or bools, got " ^ string_of_arg v
            ^ ". Annotate it, e.g. `i: Int[Tensor, \"n\"] = ...`"))
    | v -> raise (TypeError ("an index must be an int, got " ^ string_of_arg v))
  in
  if not ok then
    raise
      (TypeError
         (Printf.sprintf "index %s may be out of range for a dim of size %s"
            (match i with
            | LiteralInt k -> string_of_int k
            | SymInt v -> string_of_dim v
            | _ -> "of unknown value")
            (string_of_dim dim)))

(* a dim of x[items], or the shape of an array of indices, which stands where
   the dims it took were *)
type slot = Plain of string | Indexed of string list

(* whether l has at least one dim, if that's known *)
let has_dims (l : string list) : bool option =
  let l = Z3utils.expand l in
  if l = [] then Some false
  else if
    List.exists (fun d -> not (Z3utils.is_list_var d)) l
    || Z3utils.prove
         (Z3.Arithmetic.mk_ge Z3utils.ctx (length_expr l) (mk_int_numeral 1))
  then Some true
  else None

(* torch's advanced indexing: the arrays of indices broadcast to one shape. it
   goes where they are, if they're next to each other, and first otherwise. an
   int, or an array with no dims, isn't one of them: it only drops its dim *)
let place_indexed (slots : slot list) : string list =
  let slots =
    List.filter
      (function Indexed l -> has_dims l <> Some false | Plain _ -> true)
      slots
  in
  let arrays =
    List.filter_map (function Indexed l -> Some l | Plain _ -> None) slots
  in
  let plain =
    List.filter_map (function Plain d -> Some d | Indexed _ -> None)
  in
  let rec split before = function
    | (Plain _ as d) :: rest -> split (d :: before) rest
    | l -> (List.rev before, l)
  in
  match arrays with
  | [] -> plain slots
  | first :: others ->
      let shape =
        List.fold_left
          (fun acc l ->
            match broadcast_pair acc l with
            | Some r -> r
            | None ->
                raise
                  (TypeError
                     (Printf.sprintf
                        "arrays of indices of shapes %s and %s don't broadcast"
                        (string_of_dims acc) (string_of_dims l))))
          first others
      in
      let before, rest = split [] slots in
      let after, middle = split [] (List.rev rest) in
      let before = plain before
      and middle = List.rev (plain middle)
      and after = List.rev (plain after) in
      let unclear what =
        raise
          (TypeError
             ("where the dims of several arrays of indices go isn't known, as "
            ^ what))
      in
      if middle = [] then before @ shape @ after
      else if
        List.exists (fun l -> l <> first) others
        && List.exists (fun l -> has_dims l = None) arrays
      then unclear "one of them may have no dims"
      else if before <> [] && has_dims middle <> Some true then
        unclear
          (string_of_dims middle ^ ", which is between them, may have no dims")
      else shape @ before @ middle @ after

(* the dims of x[items]: each item takes one of x's leading dims, or as many as
   a mask has. the values in an array of indices aren't known, so whether
   they're in range isn't checked *)
let slice_dims (dims : string list) (items : arg item list) : string list =
  let shape_of what = function
    | Dimensions l -> l
    | v ->
        raise
          (TypeError
             ("expected an array of " ^ what ^ ", got " ^ string_of_arg v))
  in
  let mask_dims m =
    match Z3utils.expand (shape_of "bools" m) with
    | [] -> raise (TypeError "a mask with no dims isn't supported in an index")
    | l -> l
  in
  let rec go dims items =
    match (items, Z3utils.expand dims) with
    | [], rest -> List.map (fun d -> Plain d) rest
    | NewAxis :: items, rest ->
        Plain (Z3utils.add_to_solver (mk_int_numeral 1)) :: go rest items
    | Rest :: _, _ -> raise (TypeError "only one ... is supported in an index")
    | Mask m :: items, rest ->
        let mask = mask_dims m in
        let count = Z3utils.fresh_dim ~label:"count of true" () in
        (match mask with
        | [ d ] when not (Z3utils.is_list_var d) ->
            Z3utils.add
              [
                Z3.Arithmetic.mk_le Z3utils.ctx (Z3utils.mk_int count)
                  (Z3utils.mk_int d);
              ]
        | _ -> ());
        Indexed [ count ] :: go (masked mask mask rest) items
    | _ :: _, [] -> raise (TypeError "too many indices for the array's dims")
    | Range (a, b, c) :: items, d :: rest when not (Z3utils.is_list_var d) ->
        let d = slice_dim d (a, b, c) in
        Plain d :: go rest items
    | Point i :: items, d :: rest when not (Z3utils.is_list_var d) ->
        check_index d i;
        go rest items
    | Points is :: items, d :: rest when not (Z3utils.is_list_var d) ->
        List.iter (check_index d) is;
        let n = Z3utils.add_to_solver (mk_int_numeral (List.length is)) in
        Indexed [ n ] :: go rest items
    | Ints i :: items, d :: rest when not (Z3utils.is_list_var d) -> (
        match i with
        | LiteralInt _ | SymInt _ | Int ->
            check_index d i;
            go rest items
        | i ->
            let l = shape_of "ints" i in
            Indexed l :: go rest items)
    | _ :: _, (d :: _ as dims) -> go (unfolded d dims) items
  and unfolded d dims =
    if Z3utils.can_unfold d then (
      Z3utils.unfold ~right:false d;
      dims)
    else
      raise
        (TypeError
           ("can't slice " ^ string_of_dims dims
          ^ ": the dims to slice aren't known"))
  (* the dims after those that a mask takes, which have to be its own *)
  and masked whole mask dims =
    let mismatch () =
      raise
        (TypeError
           (Printf.sprintf "a mask of shape %s can't index dims %s"
              (string_of_dims whole) (string_of_dims dims)))
    in
    match (mask, Z3utils.expand dims) with
    | [], rest -> rest
    | m :: mask, d :: rest when m = d -> masked whole mask rest
    | m :: mask, d :: rest
      when not (Z3utils.is_list_var m || Z3utils.is_list_var d) ->
        if Z3utils.prove_int_eq (Z3utils.mk_int m) (Z3utils.mk_int d) then
          masked whole mask rest
        else mismatch ()
    | m :: _, (d :: _ as dims)
      when Z3utils.is_list_var d && not (Z3utils.is_list_var m) ->
        masked whole mask (unfolded d dims)
    | _ -> mismatch ()
  in
  let rec split before = function
    | [] -> None
    | Rest :: after -> Some (List.rev before, after)
    | i :: rest -> split (i :: before) rest
  in
  place_indexed
  @@
  match split [] items with
  | None -> go dims items
  | Some (before, after) ->
      (* the items after ... take the last dims *)
      let taken =
        List.fold_left
          (fun n -> function
            | NewAxis -> n
            | Mask m ->
                let l = mask_dims m in
                if List.exists Z3utils.is_list_var l then
                  raise
                    (TypeError
                       ("how many dims a mask of shape " ^ string_of_dims l
                      ^ " takes after ... isn't known"));
                n + List.length l
            | _ -> n + 1)
          0 after
      in
      let rec last_dims k dims =
        let dims = Z3utils.expand dims in
        if k = 0 then (dims, [])
        else
          match List.rev dims with
          | [] -> raise (TypeError "too many indices for the array's dims")
          | d :: rest when not (Z3utils.is_list_var d) ->
              let front, back = last_dims (k - 1) (List.rev rest) in
              (front, back @ [ d ])
          | d :: _ ->
              if Z3utils.can_unfold d then (
                Z3utils.unfold ~right:true d;
                last_dims k dims)
              else
                raise
                  (TypeError
                     ("can't slice " ^ string_of_dims dims
                    ^ ": the last dims aren't known"))
      in
      let front, back = last_dims taken dims in
      let front = go front before in
      front @ go back after

(* the dims an entry of a parameter's shape stands for inside the function's
   body. its dimension and spread variables become rigid: unknowns that stand
   for whatever a caller passes, and that only ever equal themselves *)
let rigid_entry
    ((var_mapping, spread_mapping, param_mapping) as mapping : mapping_type)
    (e : entry) : string list * mapping_type =
  match e with
  | Id x
    when (not (StringMap.mem x var_mapping))
         && not (StringMap.mem x param_mapping) ->
      let d = Z3utils.fresh_dim ~label:x () in
      ( [ d ],
        ( StringMap.add x (Z3utils.mk_int d) var_mapping,
          spread_mapping,
          param_mapping ) )
  | Spread a when not (StringMap.mem a spread_mapping) ->
      let l = Z3utils.fresh_list ~label:a () in
      ([ l ], (var_mapping, StringMap.add a [ l ] spread_mapping, param_mapping))
  | Spread a -> (Z3utils.expand (StringMap.find a spread_mapping), mapping)
  | Broadcast a ->
      (* some shape that broadcasts to a's dims: that's all that's known
         about it, so it has at most as many *)
      let target = Z3utils.expand (StringMap.find a spread_mapping) in
      let l = Z3utils.fresh_list ~label:("#" ^ a) () in
      Hashtbl.replace Z3utils.broadcast_targets l target;
      Z3utils.add
        [
          Z3.Arithmetic.mk_le Z3utils.ctx (Z3utils.rank_of_list l)
            (length_expr target);
        ];
      ([ l ], mapping)
  | BroadcastDim x ->
      (* x or 1. an x not bound yet is rigid like any other dim *)
      let v, mapping =
        match expr_of_dim (Id x) mapping with
        | Ok v -> (v, mapping)
        | Error (Unknown_param _) when not (StringMap.mem x param_mapping) ->
            let d = Z3utils.mk_int (Z3utils.fresh_dim ~label:x ()) in
            (d, (StringMap.add x d var_mapping, spread_mapping, param_mapping))
        | Error err -> raise (TypeError (show_dim_error err))
      in
      let d = Z3utils.fresh_dim ~label:(string_of_entry e) () in
      let ed = Z3utils.mk_int d in
      Z3utils.add
        [
          Z3.Boolean.mk_or Z3utils.ctx
            [
              Z3.Boolean.mk_eq Z3utils.ctx ed v;
              Z3.Boolean.mk_eq Z3utils.ctx ed (mk_int_numeral 1);
            ];
        ];
      ([ d ], mapping)
  | Id _ | Int _ | Add _ | Sub _ | Mul _ | Div _ | Min _ | Max _ | Prod _
  | Rank _ | Index _ -> (
      match expr_of_dim e mapping with
      | Ok v ->
          (* a caller's dimension equals v, so v is a natural number here *)
          let d = Z3utils.add_to_solver v in
          Z3utils.label_dim d (lazy (string_of_entry e));
          ([ d ], mapping)
      | Error err -> raise (TypeError (show_dim_error err)))
  | Drop _ | Keep _ | Broadcasted _ | Permute _ | Swap _ | SetAt _ | InsertAt _
    -> (
      match derived_dims e mapping with
      | Some l -> (l, mapping)
      | None ->
          raise
            (TypeError
               ("Cannot compute " ^ string_of_entry e ^ " for "
              ^ explain_spreads e mapping)))

(* a parameter's value inside the body; later parameters and the return type
   may refer to its name *)
let rigid_param (mapping : mapping_type) ((name, typ) : string * typ) :
    arg * mapping_type =
  let arg, (var_mapping, spread_mapping, param_mapping) =
    match typ with
    | TypeInt ->
        let v = Z3utils.mk_string () in
        Z3utils.label_dim v (lazy name);
        (SymInt v, mapping)
    | TypeLiteralInt i -> (LiteralInt i, mapping)
    | IntExpr e -> (
        match expr_of_dim e mapping with
        | Ok v -> (SymInt (define_int ~label:name v), mapping)
        | Error err -> raise (TypeError (show_dim_error err)))
    | Nparray l ->
        let dims, mapping =
          List.fold_left
            (fun (dims, mapping) e ->
              let d, mapping = rigid_entry mapping e in
              (dims @ d, mapping))
            ([], mapping) l
        in
        (Dimensions dims, mapping)
    | TypeShape _ -> raise (TypeError "shape parameters aren't supported")
    | TypeTuple _ -> raise (TypeError "tuple parameters aren't supported")
    | TypeOptional _ -> raise (TypeError "Optional parameters aren't supported")
  in
  (arg, (var_mapping, spread_mapping, StringMap.add name arg param_mapping))

(* match a value against a type whose names are bound by mapping; unbound
   names get bound, as for a signature's exists *)
let rec match_typ (what : string) (typ : typ) (value : arg)
    (mapping : mapping_type) : mapping_type =
  match (typ, value) with
  | TypeTuple ts, Tuple vs when List.length ts = List.length vs ->
      snd
        (List.fold_left2
           (fun (i, mapping) t v ->
             (i + 1, match_typ (Printf.sprintf "%s[%d]" what i) t v mapping))
           (0, mapping) ts vs)
  | TypeTuple ts, Sizes l
    when Option.fold ~none:false
           ~some:(fun vs -> List.length vs = List.length ts)
           (ints_of_sizes l) ->
      match_typ what typ (Tuple (Option.get (ints_of_sizes l))) mapping
  | TypeTuple ts, _ ->
      raise
        (TypeError
           (Printf.sprintf "%s is %s, expected a tuple of %d" what
              (string_of_arg value) (List.length ts)))
  (* None, or a value of the type. an Optional result checks as its value,
     since its None is one too *)
  | TypeOptional _, Tuple [] -> mapping
  | TypeOptional t, Maybe v | TypeOptional t, v -> match_typ what t v mapping
  | _, Maybe _ ->
      raise
        (TypeError
           (Printf.sprintf "%s is %s, which may be None, expected %s" what
              (string_of_arg value) (string_of_typ typ)))
  | _ -> match_one what typ value mapping

and match_one (what : string) (typ : typ) (value : arg) (mapping : mapping_type)
    : mapping_type =
  best_failure := None;
  current_params := [| (what, typ, value) |];
  match check_and_update_mapping typ value mapping [] [] with
  | Some mapping -> mapping
  | None ->
      raise
        (TypeError
           (match !best_failure with
           | Some f -> f.message ()
           | None -> what ^ " is not a " ^ string_of_typ typ))

(* check a function's body once, for every caller: the parameters' dimension
   and spread variables are rigid, so a body that checks is correct for every
   shape a caller could pass. callers are checked against the signature only.
   env holds the functions the body may call. with infer, the body may assume
   sign facts about the parameters, and the result is the requires they add *)
(* the callees that checking a body looked up. with the body and its signature,
   they determine the result (see shapecheck.ml's rounds) *)
let looked_up : (string, callee option) Hashtbl.t = Hashtbl.create 16

let look_up (env : (string * callee) list) (f : string) : callee option =
  let callee = List.assoc_opt f env in
  Hashtbl.replace looked_up f callee;
  callee

(* for each function checked last with one, the assert that's always reached and
   that can't hold. it isn't a type error: the function never returns, so it
   never gets a shape wrong. it may be a case that a caller can't choose *)
let failing : (string, string) Hashtbl.t = Hashtbl.create 16

(* for each function checked last that has an error: how many statements were
   checked before it, and the message if the error is there whatever the function is
   given, if it gets that far (see Fixed) *)
let stopped : (string, int * string option) Hashtbl.t = Hashtbl.create 16
let passed_statements = ref 0

let check_body ~(infer : bool) (env : (string * callee) list) (fd : fundef) :
    constr list * constr list * entry option list =
  Hashtbl.remove failing fd.name;
  Hashtbl.remove stopped fd.name;
  passed_statements := 0;
  let in_fn what f =
    try f () with
    | TypeError m ->
        if not (Hashtbl.mem stopped fd.name) then
          Hashtbl.replace stopped fd.name (!passed_statements, fixed_in m);
        raise (TypeError ("in " ^ fd.name ^ what ^ ": " ^ m))
    | KindError m -> raise (KindError ("in " ^ fd.name ^ what ^ ": " ^ m))
  in
  in_fn "" (fun () -> check_signature fd.sg);
  (* the body may call the function itself *)
  let env = (fd.name, Sig fd.sg) :: env in
  let opaque : (string, string) Hashtbl.t = Hashtbl.create 4 in
  (* offer the sign facts about an opaque int, whose label must name it *)
  let assume_sign label v inf =
    let taken l =
      List.exists (fun (_, c) -> c = Le (Int 0, Id l)) inf.candidates
    in
    let rec name i =
      let l = if i = 1 then label else Printf.sprintf "%s (%d)" label i in
      if taken l then name (i + 1) else l
    in
    let x = name 1 in
    let at_least k =
      (Z3.Arithmetic.mk_ge Z3utils.ctx v (mk_int_numeral k), Le (Int k, Id x))
    in
    inf.candidates <- (at_least 1 :: inf.candidates) @ [ at_least 0 ]
  in
  (* an int that nothing is known about, which may be negative. as a size,
     it's assumed not to be, and that's reported *)
  let opaque_int label =
    let v = Z3utils.mk_string () in
    Z3utils.label_dim v (lazy label);
    Option.iter (assume_sign label (Z3utils.mk_int v)) !inference;
    SymInt v
  in
  let rec opaque_ints label = function
    | Int -> opaque_int label
    | Tuple vs ->
        Tuple
          (List.mapi
             (fun i v -> opaque_ints (Printf.sprintf "%s[%d]" label i) v)
             vs)
    | v -> v
  in
  let local_value locals x =
    match StringMap.find_opt x locals with
    | Some v -> v
    | None -> raise (TypeError ("unbound variable " ^ x))
  in
  let rec eval locals = function
    | Var x -> (
        match local_value locals x with
        | Arrays _ ->
            (* another name for it would miss what's appended later *)
            raise
              (TypeError
                 ("`" ^ x
                ^ "` is a list, which can only be appended to, indexed, looped \
                   over, stacked or concatenated"))
        | v -> v)
    | Lit i -> LiteralInt i
    | Shape ts ->
        let sizes = function
          | Sizes l -> List.map (fun d -> Left d) l
          | Tuple vs -> List.map (fun v -> Right v) vs
          | v ->
              raise
                (TypeError ("expected a tuple of ints, got " ^ string_of_arg v))
        in
        let items =
          match ts with
          | [ t ] when match t with Splat _ -> false | _ -> true -> (
              match eval locals t with
              | (Sizes _ | Tuple _) as v -> sizes v
              | v -> [ Right v ])
          | _ ->
              List.concat_map
                (function
                  | Splat t -> sizes (eval locals t)
                  | t -> [ Right (eval locals t) ])
                ts
        in
        (* the ints become dims together, since only one may be -1 *)
        let dims =
          dims_of_shape
            (List.filter_map
               (function Right v -> Some v | Left _ -> None)
               items)
        in
        let rec place items dims =
          match (items, dims) with
          | [], _ -> []
          | Left d :: items, _ -> d :: place items dims
          | Right _ :: items, d :: dims -> d :: place items dims
          | Right _ :: _, [] -> assert false
        in
        Sizes (place items dims)
    | Splat _ -> raise (TypeError "* is only supported in a shape")
    | Opaque (label, key, t) -> (
        match eval locals t with
        | (SymInt _ | LiteralInt _) as v -> v
        | Dimensions l when not (all_ones (Z3utils.expand l)) ->
            raise
              (TypeError
                 (label ^ " needs a single value, got "
                 ^ string_of_arg (Dimensions l)))
        | Int | Dimensions _ -> (
            match Option.bind key (Hashtbl.find_opt opaque) with
            | Some v -> SymInt v
            | None ->
                let v = opaque_int label in
                (match (key, v) with
                | Some k, SymInt v -> Hashtbl.replace opaque k v
                | _ -> ());
                v)
        | v ->
            raise
              (TypeError (label ^ " needs a number, got " ^ string_of_arg v)))
    | Each (i, x, s, t) ->
        let vs =
          match eval locals s with
          | Tuple vs -> vs
          | Sizes l -> (
              match ints_of_sizes l with
              | Some vs -> vs
              | None ->
                  raise
                    (TypeError
                       ("can't loop over shape " ^ string_of_dims l
                      ^ ", whose number of dims isn't known")))
          | v -> raise (TypeError ("can't loop over " ^ string_of_arg v))
        in
        Tuple
          (List.mapi
             (fun k v ->
               let locals =
                 match i with
                 | Some i -> StringMap.add i (LiteralInt k) locals
                 | None -> locals
               in
               eval (StringMap.add x v locals) t)
             vs)
    | Scalar -> Dimensions []
    | Tup ts -> Tuple (List.map (eval locals) ts)
    | List ts ->
        List.fold_left append_array (Arrays None) (List.map (eval locals) ts)
    | Append (xs, x) -> append_array (list_of locals xs) (eval locals x)
    | Stacked xs -> (
        match list_of locals xs with
        | Arrays (Some l) -> Dimensions l
        | Arrays None -> Dimensions [ Z3utils.add_to_solver (mk_int_numeral 0) ]
        | v -> raise (TypeError ("expected a list, got " ^ string_of_arg v)))
    | If (c, a, b) -> (
        let c = condition locals c in
        let given c f =
          Derivation.branch (fun () -> given ~expand:expand_arg c f)
        in
        let a, on_a = given c (fun () -> eval locals a) in
        let b, on_b =
          given (Z3.Boolean.mk_not Z3utils.ctx c) (fun () -> eval locals b)
        in
        Derivation.note (If (false, on_a, on_b));
        match (a, b) with
        | Some a, Some b -> merge c a b
        | Some v, None | None, Some v -> v
        | None, None -> raise Unreachable)
    | Slice (t, items) -> (
        (* in Python's order, which is also the derivation's *)
        let v = eval locals t in
        let opt = Option.map (eval locals) in
        let items =
          List.map
            (function
              | Range (a, b, c) ->
                  let a = opt a in
                  let b = opt b in
                  Range (a, b, opt c)
              | Point i -> Point (eval locals i)
              | Points is -> Points (List.map (eval locals) is)
              | Ints i -> Ints (eval locals i)
              | Mask m -> Mask (eval locals m)
              | NewAxis -> NewAxis
              | Rest -> Rest)
            items
        in
        match (v, items) with
        | Dimensions l, _ -> Dimensions (slice_dims l items)
        | Sizes l, [ Range (a, b, c) ] -> Sizes (slice_sizes l (a, b, c))
        | Sizes l, [ Point i ] -> index_sizes l i
        | Tuple vs, [ Point i ] -> (
            match
              Option.bind
                (Option.bind (int_value i) Z3utils.determined_int)
                (fun k ->
                  let k = if k < 0 then List.length vs + k else k in
                  if k < 0 then None else List.nth_opt vs k)
            with
            | Some v -> v
            | None -> raise (TypeError "index out of range for a tuple"))
        | v, _ -> raise (TypeError ("can't slice " ^ string_of_arg v)))
    | Call (f, ts) as t -> (
        let args = List.map (eval locals) ts in
        try
          opaque_ints (string_of_term t)
            (match look_up env f with
            | Some (Sig sg) ->
                let v = check_sig sg args in
                note_needed f [ sg ] args;
                v
            | Some (Overloads sgs) ->
                let v = check_overload_sigs sgs args in
                note_needed f sgs args;
                v
            | None -> raise (TypeError "unknown function"))
        with TypeError m -> raise (TypeError (f ^ ": " ^ m)))
  and list_of locals = function
    | Var x -> local_value locals x
    | t -> eval locals t
  (* a test, as a solver term *)
  and condition locals (c : cond) : Z3.Expr.expr =
    let ctx = Z3utils.ctx in
    let unknown () = Z3.Boolean.mk_const_s ctx (Z3utils.mk_string ()) in
    (* a comparison of arrays is an array, which is only a bool if it has one
       element *)
    let testable v =
      match v with
      | Dimensions l when not (all_ones (Z3utils.expand l)) ->
          raise
            (TypeError
               ("a condition must be a single value, and this tests "
              ^ string_of_arg v))
      | _ -> ()
    in
    match c with
    | Not c -> Z3.Boolean.mk_not ctx (condition locals c)
    | And cs ->
        Z3.Boolean.mk_and ctx
          (operands locals ~all:true
             ~until:(fun cs -> Z3.Boolean.mk_and ctx cs)
             cs)
    | Or cs ->
        Z3.Boolean.mk_or ctx
          (operands locals ~all:false
             ~until:(fun cs -> Z3.Boolean.mk_not ctx (Z3.Boolean.mk_or ctx cs))
             cs)
    | Truth t -> (
        let v = eval locals t in
        match int_value v with
        | Some e ->
            Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx e (mk_int_numeral 0))
        | None ->
            testable v;
            unknown ())
    | Cmp (op, a, b) -> (
        let a = eval locals a in
        let b = eval locals b in
        let items = function
          | Sizes l -> ints_of_sizes l
          | Tuple l -> Some l
          | _ -> None
        in
        match (int_value a, int_value b) with
        | _ when op = CmpEq && items a <> None && items b <> None ->
            (* shapes are equal if they have as many dims, each equal *)
            let a = Option.get (items a) and b = Option.get (items b) in
            if List.length a <> List.length b then Z3.Boolean.mk_false ctx
            else
              Z3.Boolean.mk_and ctx
                (List.map2
                   (fun a b ->
                     match (int_value a, int_value b) with
                     | Some a, Some b -> Z3.Boolean.mk_eq ctx a b
                     | _ -> unknown ())
                   a b)
        | Some a, Some b -> (
            match op with
            | CmpLt -> Z3.Arithmetic.mk_lt ctx a b
            | CmpLe -> Z3.Arithmetic.mk_le ctx a b
            | CmpEq -> Z3.Boolean.mk_eq ctx a b)
        | _ ->
            testable a;
            testable b;
            unknown ())
  (* the operands of an and or an or. each one runs only if those before it
     don't decide the value, so what it says holds only then *)
  and operands locals ~all ~until cs =
    let steps = ref [] in
    let values =
      List.fold_left
        (fun before c ->
          let values, l =
            Derivation.record @@ fun () ->
            match before with
            | [] -> [ condition locals c ]
            | _ -> (
                match
                  given ~expand:Fun.id (until before) (fun () ->
                      condition locals c)
                with
                | Some c -> before @ [ c ]
                | None ->
                    Derivation.note Dead;
                    before)
          in
          steps := !steps @ [ (total_cond c, l) ];
          values)
        [] cs
    in
    Derivation.operands ~all !steps;
    values
  in
  let constr_value ?positive mapping c =
    match constr_expr ?positive c mapping with
    | Ok e -> e
    | Error (Unknown_param x) when List.mem x fd.sg.exists ->
        raise (TypeError ("the return value doesn't determine " ^ x))
    | Error err -> raise (TypeError (show_dim_error err))
  in
  let local x locals =
    match StringMap.find_opt x locals with
    | Some v -> v
    | None -> raise (TypeError ("unbound variable " ^ x))
  in
  let splits = ref 0 and max_splits = 4 in
  (* whether this is in a branch or a loop, and whether there was a return *)
  let nested = ref false and left = ref false in
  let within_block f =
    let saved = !nested in
    nested := true;
    Fun.protect f ~finally:(fun () -> nested := saved)
  in
  (* note an assert that's always reached, and that can't hold, given what is
     known. what's inferred may be more than running it needs, so that's said *)
  let can_hold (label : string) (e : Z3.Expr.expr) : unit =
    if
      (not !nested) && (not !left)
      && (not (Hashtbl.mem failing fd.name))
      && Z3utils.within Z3utils.quick_ms (fun () -> Z3utils.check [ e ])
         = Z3.Solver.UNSATISFIABLE
      && satisfiable ()
    then
      let given = fd.sg.inferred @ List.rev (inferred_so_far ()) in
      Hashtbl.replace failing fd.name
        ("in " ^ fd.name ^ label ^ ": this assert always fails"
        ^
        if given = [] then ""
        else
          ", given that the function requires "
          ^ String.concat ", " (List.map string_of_inferred given))
  in
  (* what the enclosing loop does with its carried locals at a break, and at a
     continue *)
  let on_break = ref (fun (_ : arg list) -> ()) in
  let on_continue = ref (fun (_ : arg list) -> ()) in
  let in_loop ~break ~continue f =
    let saved = (!on_break, !on_continue) in
    let path = Option.map (fun inf -> inf.path) !naming in
    on_break := break;
    on_continue := continue;
    Fun.protect
      (fun () -> within_block f)
      ~finally:(fun () ->
        (* a test that one iteration passed says nothing after the loop *)
        Option.iter
          (fun inf -> inf.path <- Option.value ~default:[] path)
          !naming;
        on_break := fst saved;
        on_continue := snd saved)
  in
  (* the carried locals after a loop that may break: what's the same at every
     way out is known. gives what to call at each, and then the values *)
  let exits here carried before =
    let before = List.map expand_arg before in
    let marks = ref (List.map (fun _ -> []) carried) in
    let leave values =
      (* code that can't run isn't a way out *)
      if Z3utils.check [] <> Z3.Solver.UNSATISFIABLE then
        marks :=
          List.map2
            (fun (((_, y), v), old) now ->
              match differences v now with
              | None ->
                  here (fun () ->
                      raise
                        (TypeError
                           (Printf.sprintf
                              "`%s` is %s before the loop, and %s where it's \
                               left"
                              y (string_of_arg v) (string_of_arg now))))
              | Some d when old = [] -> d
              | Some d -> List.map2 either old d)
            (List.combine (List.combine carried before) !marks)
            values
    in
    (leave, fun () -> List.map2 loosen before !marks)
  in
  (* kinds: the names annotations may use; mapping: their values. in a loop's
     body, or a branch, the walk may fall off the end, and gives the locals
     there. it's None if every path returns or raises *)
  let rec walk ?at ?(loop = false) locals kinds mapping stmts =
    try steps ?at ~loop locals kinds mapping stmts
    with Unreachable ->
      (* what's known by now contradicts itself, so it doesn't run *)
      Derivation.note Dead;
      None
  and steps ?at ~loop locals kinds mapping = function
    | [] -> Some locals
    | At (line, text, stmt) :: rest ->
        incr passed_statements;
        Hashtbl.reset judged;
        Hashtbl.remove stopped fd.name;
        walk ~at:(line, text) ~loop locals kinds mapping (stmt :: rest)
    | stmt :: rest -> (
        let label =
          match at with
          | Some (line, text) -> Printf.sprintf ", line %d, `%s`" line text
          | None -> ", `" ^ string_of_stmt stmt ^ "`"
        in
        let here f = in_fn label f in
        match stmt with
        | At _ -> assert false (* unwrapped above *)
        | Return t ->
            if loop then
              here (fun () ->
                  raise (TypeError "return inside a loop isn't supported"));
            if rest <> [] then
              here (fun () -> raise (TypeError "statements after return"));
            let result = ref Int in
            with_relations (fun () ->
                let v = here (fun () -> eval locals t) in
                let mapping =
                  here (fun () -> match_typ "return value" fd.sg.ret v mapping)
                in
                result := v;
                List.iter
                  (fun c ->
                    here (fun () ->
                        if not (Z3utils.prove (constr_value mapping c)) then
                          raise
                            (TypeError
                               ("Postcondition not provable: "
                              ^ string_of_constr c mapping))))
                  fd.sg.ensures);
            left := true;
            returns ();
            returned_ints fd.sg.ret !result;
            None
        | Raise -> None
        | Never message ->
            (* no Dead step: what precedes it, like an assert, may be why *)
            if satisfiable () then here (fun () -> raise (TypeError message));
            None
        | Break names ->
            !on_break
              (List.map (fun x -> here (fun () -> local x locals)) names);
            None
        | Continue names ->
            !on_continue
              (List.map (fun x -> here (fun () -> local x locals)) names);
            None
        | Cond (test, body, orelse, names) -> (
            let c =
              with_relations (fun () -> here (fun () -> condition locals test))
            in
            let not_c = Z3.Boolean.mk_not Z3utils.ctx c in
            let branch e stmts =
              Derivation.branch @@ fun () ->
              on_path locals test (e == c) e @@ fun () ->
              within_block @@ fun () ->
              given
                ~expand:(Option.map (StringMap.map expand_arg))
                e
                (fun () -> walk ~loop locals kinds mapping stmts)
            in
            let a, on_a = branch c body in
            let b, on_b = branch not_c orelse in
            (* values that can't be joined, like arrays with different numbers
               of dims: what follows is checked after each branch instead *)
            let split c not_c body orelse =
              incr splits;
              Fun.protect ~finally:(fun () -> decr splits) @@ fun () ->
              (* what the branch asserted, when it was checked by itself, may
                 leave nothing after it that can run. and nothing is after one
                 that returned *)
              let branch c stmts (ended, first) =
                match ended with
                | Some (Some _) -> (
                    match branch c (stmts @ rest) with
                    | None, steps -> (None, first @ steps)
                    | r -> r)
                | _ -> (ended, first)
              in
              let a, on_a = branch c body (a, on_a) in
              let b, on_b = branch not_c orelse (b, on_b) in
              Derivation.note (If (true, on_a, on_b));
              match (a, b) with
              | Some (Some a), Some (Some b) ->
                  let join _ v w =
                    match (v, w) with
                    | Some v, Some w when v = w -> Some v
                    | Some v, Some w -> (
                        try Some (attempt (fun () -> merge c v w))
                        with TypeError _ -> None)
                    | _ -> None
                  in
                  Some (StringMap.merge join a b)
              | Some (Some l), _ ->
                  Z3utils.add [ c ];
                  Some l
              | _, Some (Some l) ->
                  Z3utils.add [ not_c ];
                  Some l
              | _ -> None
            in
            let after l =
              List.fold_left
                (fun acc x -> StringMap.add x (here (fun () -> local x l)) acc)
                locals names
            in
            let continue l =
              Derivation.note (If (false, on_a, on_b));
              walk ~loop l kinds mapping rest
            in
            let can_split () =
              (* with nothing after it here, what's after an `if` that it's in
                 may still need them. a loop does, next time *)
              not ((rest = [] && loop) || !splits >= max_splits)
            in
            (* past a branch that ends, the other one ran, and may itself have
               left values that couldn't be joined *)
            let only l e taken =
              match attempt (fun () -> after l) with
              | locals ->
                  Z3utils.add [ e ];
                  went locals test taken;
                  continue locals
              | exception (TypeError _ as err) ->
                  if can_split () then split c not_c body orelse else raise err
            in
            match (a, b) with
            | Some (Some la), Some (Some lb) -> (
                let join () =
                  List.fold_left
                    (fun acc x ->
                      let v =
                        here (fun () -> merge c (local x la) (local x lb))
                      in
                      StringMap.add x v acc)
                    locals names
                in
                match attempt join with
                | locals -> continue locals
                | exception (TypeError why as err) -> (
                    if not (can_split ()) then raise err;
                    try split c not_c body orelse
                    with TypeError m ->
                      raise
                        (TypeError
                           (m ^ "\n  checked after each branch, because " ^ why))
                    ))
            | Some (Some l), _ -> only l c true
            | _, Some (Some l) -> only l not_c false
            | Some None, Some None when rest <> [] && satisfiable () ->
                here (fun () -> raise (TypeError "statements after return"))
            | _ ->
                (* one branch returns, and the other can't run: the test is
                   known to hold, or not to, so the rest doesn't run either *)
                Derivation.note (If (false, on_a, on_b));
                None)
        | Let (x, t) ->
            let v = with_relations (fun () -> here (fun () -> eval locals t)) in
            walk ~loop (StringMap.add x v locals) kinds mapping rest
        | Unpack (xs, t) ->
            let vs =
              with_relations @@ fun () ->
              here (fun () ->
                  let v = eval locals t in
                  let items =
                    match v with
                    | Sizes l -> ints_of_sizes l
                    | Tuple vs -> Some vs
                    | _ -> None
                  in
                  match items with
                  | Some vs when List.length vs = List.length xs -> vs
                  | _ ->
                      raise
                        (TypeError
                           (Printf.sprintf "can't unpack %s into %d names"
                              (string_of_arg v) (List.length xs))))
            in
            let locals =
              List.fold_left2 (fun l x v -> StringMap.add x v l) locals xs vs
            in
            walk ~loop locals kinds mapping rest
        | Assume c ->
            (* the assert passed, so c holds from here on. a quotient needs a
               positive divisor, which may be inferred like a size (x % 0
               raises). a fact that can't be stated, e.g. about a tensor, is
               dropped, as dropping an assert is sound *)
            let mapping' = (StringMap.empty, StringMap.empty, locals) in
            let positive e =
              prove_or_infer
                (Z3.Arithmetic.mk_gt Z3utils.ctx e (mk_int_numeral 0))
            in
            (* infer nothing for a fact that would be dropped anyway *)
            let statable =
              Result.is_ok (constr_expr ~positive:(fun _ -> true) c mapping')
            in
            if statable then
              match constr_expr ~positive c mapping' with
              | Ok e ->
                  can_hold label e;
                  learn e;
                  (* the signature has those that always run *)
                  if not (List.mem c fd.sg.ensures) then pass c mapping'
              | Error _ -> ()
            else
              (* a comparison with an array of several elements isn't a bool *)
              StringMap.iter
                (fun x v ->
                  match v with
                  | Dimensions l
                    when constr_mentions c x
                         && not (all_ones (Z3utils.expand l)) ->
                      here (fun () ->
                          raise
                            (TypeError
                               ("a condition must be a single value, and this \
                                 tests " ^ string_of_arg v)))
                  | _ -> ())
                locals;
            walk ~loop locals kinds mapping rest
        | Assert c ->
            let e = here (fun () -> condition locals c) in
            can_hold label e;
            Z3utils.add [ e ];
            walk ~loop locals kinds mapping rest
        | Must (c, message) ->
            let e = here (fun () -> condition locals c) in
            if Z3utils.check [ e ] = Z3.Solver.UNSATISFIABLE && satisfiable ()
            then here (fun () -> raise (TypeError message));
            Z3utils.add [ e ];
            walk ~loop locals kinds mapping rest
        | Loop (carried, body) ->
            (* checking the body once, from the locals before it, covers
               every iteration: it starts from those shapes and restores them.
               what it assumes (asserts, unfoldings) holds only if it runs,
               so it's scoped *)
            let inferred = inferred_so_far () in
            let before =
              List.map
                (fun (x, _) -> expand_arg (here (fun () -> local x locals)))
                carried
            in
            let leave, left = exits here carried before in
            (* the loop may also end without a break, or not run *)
            leave before;
            let restored values =
              List.iter2
                (fun ((_, y), before) now ->
                  if not (same_value before now) then
                    here (fun () ->
                        raise
                          (TypeError
                             (Printf.sprintf
                                "`%s` doesn't keep its shape in the loop: %s \
                                 before the body, %s after"
                                y (string_of_arg before) (string_of_arg now)))))
                (List.combine carried before)
                values
            in
            let (), rest_steps =
              Derivation.record @@ fun () ->
              Z3utils.scoped (fun () ->
                  in_loop ~break:leave ~continue:restored @@ fun () ->
                  match walk ~loop:true locals kinds mapping body with
                  | None -> ()
                  | Some after ->
                      restored
                        (List.map
                           (fun (_, y) -> here (fun () -> local y after))
                           carried))
            in
            Derivation.note
              (Loop
                 {
                   peeled = false;
                   carried =
                     List.map
                       (fun (x, _) ->
                         (x, Some (Derivation.Keep, Derivation.Keep)))
                       carried;
                   first = [];
                   rest = rest_steps;
                 });
            keep_inferred inferred;
            let locals =
              if leaves body then
                List.fold_left2
                  (fun l (x, y) v ->
                    StringMap.add x (opaque_ints (y ^ " (after the loop)") v) l)
                  locals carried (left ())
              else locals
            in
            walk ~loop locals kinds mapping rest
        | For (x, start, stop, carried, body) ->
            let ctx = Z3utils.ctx and zero = mk_int_numeral 0 in
            let bound t =
              with_relations (fun () ->
                  here (fun () ->
                      match eval locals t with
                      | (LiteralInt _ | SymInt _ | Int) as v -> int_value v
                      | v ->
                          raise
                            (TypeError
                               ("range takes ints, got " ^ string_of_arg v))))
            in
            let first = bound start in
            let last = bound stop in
            (* the number of iterations *)
            let count =
              match (first, last) with
              | Some a, Some b ->
                  let n =
                    Z3.Expr.simplify (Z3.Arithmetic.mk_sub ctx [ b; a ]) None
                  in
                  if Z3utils.prove (Z3.Arithmetic.mk_ge ctx n zero) then n
                  else
                    Z3.Boolean.mk_ite ctx
                      (Z3.Arithmetic.mk_le ctx n zero)
                      zero n
              | _ -> Z3utils.mk_int (Z3utils.fresh_dim ())
            in
            (* in the body, x <= stop - 1 *)
            let with_bounds f =
              match (!naming, last) with
              | Some inf, Some b -> (
                  match named inf b with
                  | None | Some (Int _, _) -> f ()
                  | Some (n, v) ->
                      let saved = inf.bounds in
                      let less =
                        Z3.Arithmetic.mk_sub ctx [ v; mk_int_numeral 1 ]
                      in
                      inf.bounds <- (Sub (n, Int 1), less) :: (n, v) :: saved;
                      Fun.protect f ~finally:(fun () -> inf.bounds <- saved))
              | _ -> f ()
            in
            (* in the body, an int that isn't known is still the same one
               wherever it's used *)
            let some_int = function
              | Int -> SymInt (Z3utils.mk_string ())
              | v -> v
            in
            (* the body in iteration i, where the carried locals have values.
               None if there's no such iteration *)
            let iteration ?(leave = fun _ -> ()) ?(continue = fun _ -> ()) i
                values f =
              Z3utils.scoped (fun () ->
                  in_loop ~break:leave ~continue @@ fun () ->
                  with_bounds @@ fun () ->
                  Z3utils.add
                    [
                      Z3.Arithmetic.mk_le ctx zero i;
                      Z3.Arithmetic.mk_lt ctx i count;
                    ];
                  if not (satisfiable ()) then None
                  else
                    (* it starts with these *)
                    let () = List.iter assume_sizes values in
                    let var =
                      match first with
                      | Some a ->
                          SymInt
                            (define_int ~label:x
                               (Z3.Arithmetic.mk_add ctx [ a; i ]))
                      | None -> some_int Int
                    in
                    let locals =
                      List.fold_left2
                        (fun l (x, _) v -> StringMap.add x (some_int v) l)
                        locals carried values
                    in
                    let after =
                      walk ~loop:true
                        (StringMap.add x var locals)
                        kinds mapping body
                    in
                    Some
                      (f
                         (match after with
                         | Some after ->
                             List.map
                               (fun (_, y) -> here (fun () -> local y after))
                               carried
                         (* there's no next iteration *)
                         | None -> values)))
            in
            let before =
              List.map
                (fun (x, _) -> expand_arg (here (fun () -> local x locals)))
                carried
            in
            let amounts, origins =
              let rec ints v =
                match v with
                | Dimensions l ->
                    List.filter_map
                      (fun d ->
                        if Z3utils.is_list_var d then None
                        else Some (Z3utils.mk_int d))
                      l
                | Tuple l -> List.concat_map ints l
                | Arrays (Some l) -> ints (Dimensions l)
                | Maybe v -> ints v
                | v -> Option.to_list (int_value v)
              in
              List.split
                (List.concat_map
                   (fun (x, v) ->
                     List.mapi (fun k e -> (e, Derivation.At (x, k))) (ints v))
                   (StringMap.bindings locals))
            in
            (* how the last guess says each carried local changes, and the
               steps of the last iteration that was checked *)
            let changes = ref [] and steps = ref [] in
            let iteration ?leave ?continue i values f =
              let r, l =
                Derivation.branch (fun () ->
                    iteration ?leave ?continue i values f)
              in
              steps := l;
              r
            in
            let note ?first values rest =
              let change i v =
                match (v, first) with
                | Int, _ -> None
                | _, Some (first, _) -> Some (List.nth first i, List.nth rest i)
                | _ -> Some (List.nth rest i, List.nth rest i)
              in
              if !Derivation.on then
                Derivation.note
                  (Loop
                     {
                       peeled = first <> None;
                       carried =
                         List.mapi
                           (fun i ((x, _), v) -> (x, change i v))
                           (List.combine carried values);
                       first = Option.fold ~none:[] ~some:snd first;
                       rest = !steps;
                     })
            in
            let kept = List.map (fun _ -> Derivation.Keep) carried in
            let is_int v = v = Int || int_value v <> None in
            let change what y before now =
              here (fun () ->
                  raise
                    ((if is_int before && is_int now then fun m ->
                        Irregular (y, m)
                      else fun m -> TypeError m)
                       (Printf.sprintf
                          "`%s` must keep its shape in the loop, or grow by \
                           the same amount in each iteration: it's %s before \
                           %s, %s after"
                          y (string_of_arg before) what (string_of_arg now))))
            in
            (* a list that's empty before the loop holds arrays of the shape
               that the first iteration appends. so it starts as none of
               those: what's appended in every iteration must have the shape *)
            let seeded before =
              let made = !Z3utils.made and inferred = inferred_so_far () in
              let shapes =
                if not (List.mem (Arrays None) before) then None
                else
                  iteration zero before
                    (List.map2
                       (fun v now ->
                         match (v, now) with
                         | Arrays None, Arrays (Some (_ :: l)) ->
                             Some
                               (List.map
                                  (fun d ->
                                    if Z3utils.is_list_var d then
                                      if Z3utils.made_after made d then
                                        Right None
                                      else Left d
                                    else
                                      Right
                                        (outward made amounts (Z3utils.mk_int d)))
                                  (Z3utils.expand l))
                         | _ -> None)
                       before)
              in
              Option.iter (fun inf -> inf.inferred <- inferred) !inference;
              (* the dim is only known to be one if the loop runs *)
              let dim = function
                | Left d -> d
                | Right None -> Z3utils.fresh_dim ~label:"?" ()
                | Right (Some e) ->
                    let natural = Z3.Arithmetic.mk_ge ctx e zero in
                    if Z3utils.prove natural then Z3utils.add_to_solver e
                    else
                      let d = Z3utils.fresh_dim () in
                      Z3utils.label_dim d (lazy (string_of_expr e));
                      Z3utils.add
                        [
                          Z3.Boolean.mk_implies ctx natural
                            (Z3.Boolean.mk_eq ctx (Z3utils.mk_int d) e);
                        ];
                      d
              in
              match shapes with
              | None -> before
              | Some shapes ->
                  List.map2
                    (fun v -> function
                      | None -> v
                      | Some l ->
                          Arrays
                            (Some (Z3utils.add_to_solver zero :: List.map dim l)))
                    before shapes
            in
            let one = mk_int_numeral 1 in
            let next i =
              Z3.Expr.simplify (Z3.Arithmetic.mk_add ctx [ i; one ]) None
            in
            (* iteration i shows how each carried local changes. what's
               inferred is kept only if checking any iteration doesn't cover
               this one *)
            let guess ?leave ~keep what i values =
              let inferred = inferred_so_far () in
              changes := [];
              let grown =
                iteration ?leave i values (fun after ->
                    List.map2
                      (fun ((_, y), v) now ->
                        match growth amounts v now with
                        | Some f ->
                            if !Derivation.on then
                              changes :=
                                !changes @ [ change_of amounts origins v now ];
                            f
                        | None -> change what y v now)
                      (List.combine carried values)
                      after)
              in
              (match !inference with
              | Some inf when not keep -> inf.inferred <- inferred
              | _ -> keep_inferred inferred);
              if grown = None then changes := kept;
              Option.map (fun fs i -> List.map (fun f -> f i) fs) grown
            in
            (* checking iteration i, for any i from from on, from the shapes
               it would start with, proves that they're right: iteration i + 1
               starts with what it leaves *)
            let check ~leave from at =
              let inferred = inferred_so_far () in
              Z3utils.scoped (fun () ->
                  let i = Z3utils.mk_int (Z3utils.fresh_dim ~label:"i" ()) in
                  Z3utils.add [ Z3.Arithmetic.mk_ge ctx i from ];
                  let values = at i in
                  let restored after =
                    List.iter2
                      (fun ((_, y), v) (next, now) ->
                        if not (same_value next now) then
                          change "an iteration" y v now)
                      (List.combine carried values)
                      (List.combine (at (next i)) after)
                  in
                  ignore
                    (iteration ~leave ~continue:restored i values (fun after ->
                         if after != values then restored after)));
              keep_inferred inferred
            in
            (* what a guess says of iteration i is what's known there *)
            let starts_as what values guessed =
              List.iter2
                (fun ((_, y), v) v' ->
                  if not (same_value v' v) then change what y v v')
                (List.combine carried values)
                guessed
            in
            (* after the loop, given the values at its normal end, which are
               before's if never, where that's possible. with a break, there
               may be no normal end, even if the loop runs *)
            let finish (leave, left) ?never before values =
              if leaves body then (
                let where c f =
                  Z3utils.scoped (fun () ->
                      Z3utils.add [ c ];
                      f ())
                in
                (match never with
                | None -> leave values
                | Some never ->
                    where never (fun () -> leave before);
                    where (Z3.Boolean.mk_not ctx never) (fun () -> leave values));
                left ())
              else
                let after =
                  match never with
                  | None -> values
                  | Some never ->
                      here (fun () -> List.map2 (merge never) before values)
                in
                List.iter assume_sizes after;
                after
            in
            (* each iteration changes them alike *)
            let regular before =
              let ((leave, _) as exits) = exits here carried before in
              match
                guess ~leave ~keep:false "the first iteration" zero before
              with
              | None ->
                  note before kept;
                  before (* it never runs *)
              | Some at ->
                  (* the guess was made where the loop runs, and it may not *)
                  starts_as "the loop" before (at zero);
                  check ~leave zero at;
                  note before !changes;
                  finish exits before (at count)
            in
            (* the first iteration is unlike the others, as when it sets a
               position that the others advance by one *)
            let peeled before =
              let ((leave, _) as exits) = exits here carried before in
              match
                guess ~leave ~keep:true "the first iteration" zero before
              with
              | None ->
                  note before kept;
                  before
              | Some at ->
                  let first = (!changes, !steps) in
                  let second = at one in
                  (* it may also end in a continue *)
                  if leaves body then (
                    let inferred = inferred_so_far () in
                    let restored = starts_as "the first iteration" second in
                    ignore
                      (iteration ~leave ~continue:restored zero before (fun _ ->
                           ()));
                    keep_inferred inferred);
                  let at =
                    match
                      guess ~leave ~keep:false "the second iteration" one second
                    with
                    | None ->
                        note ~first before kept;
                        fun _ -> second
                    | Some at ->
                        let at i =
                          at
                            (Z3.Expr.simplify
                               (Z3.Arithmetic.mk_sub ctx [ i; one ])
                               None)
                        in
                        Z3utils.scoped (fun () ->
                            Z3utils.add [ Z3.Arithmetic.mk_ge ctx count one ];
                            starts_as "the second iteration" second (at one));
                        check ~leave one at;
                        note ~first before !changes;
                        at
                  in
                  let never = Z3.Arithmetic.mk_le ctx count zero in
                  if Z3utils.prove (Z3.Boolean.mk_not ctx never) then
                    finish exits before (at count)
                  else finish exits ~never before (at count)
            in
            (* an int that changes some other way, like a count of what the
               body found, is only known to be an int *)
            let rec solve before =
              let regular () = regular before and peeled () = peeled before in
              try attempt regular
              with (TypeError _ | Irregular _) as err when carried <> [] -> (
                try attempt peeled with
                | TypeError _ -> give_up err
                | Irregular (y, _) -> (
                    let unknown =
                      List.map2
                        (fun (_, y') v -> if y = y' then Int else v)
                        carried before
                    in
                    if unknown = before then give_up err
                    else
                      try solve unknown
                      with TypeError _ as later -> (
                        match err with
                        | TypeError _ -> raise err
                        | _ -> raise later)))
            and give_up = function
              | Irregular (_, m) -> raise (TypeError m)
              | err -> raise err
            in
            let possible = satisfiable () in
            let after = solve (seeded before) in
            (* what's assumed of the values it leaves can't contradict what was
               known. if it did, anything after the loop would check *)
            if possible && not (satisfiable ()) then
              here (fun () ->
                  raise
                    (TypeError
                       "the shapes after this loop contradict what's known \
                        before it"));
            let locals =
              List.fold_left2
                (fun l (x, y) v ->
                  StringMap.add x (opaque_ints (y ^ " (after the loop)") v) l)
                locals carried after
            in
            walk ~loop locals kinds mapping rest
        | LetAnnot (x, typ, t) ->
            let kinds =
              here (fun () ->
                  match typ with
                  | Nparray l ->
                      List.fold_left
                        (fun acc e -> check_entry_signature acc e true)
                        kinds l
                  | IntExpr e ->
                      check_arith_signature kinds e;
                      kinds
                  | TypeInt | TypeLiteralInt _ -> kinds
                  | TypeTuple _ | TypeOptional _ | TypeShape _ ->
                      raise
                        (TypeError
                           (string_of_typ typ ^ " annotations aren't supported")))
            in
            let v, mapping =
              with_relations (fun () ->
                  let v = here (fun () -> eval locals t) in
                  ( v,
                    here (fun () ->
                        match_typ ("annotation of " ^ x) typ v mapping) ))
            in
            walk ~loop (StringMap.add x v locals) kinds mapping rest)
  in
  Z3utils.scoped (fun () ->
      let rigid_params =
        List.fold_left (fun (args, mapping) p ->
            let arg, mapping = rigid_param mapping p in
            (args @ [ (fst p, arg) ], mapping))
      in
      (* the invariant is about the int parameters, which come first, so the
         arrays' shapes may rely on it, e.g. d // h for h >= 1 *)
      let ints, arrays = List.partition is_int_typed fd.sg.params in
      let args, mapping =
        in_fn "" (fun () ->
            let args, mapping =
              rigid_params
                ([], (StringMap.empty, StringMap.empty, StringMap.empty))
                ints
            in
            assume_invariant fd.sg mapping;
            rigid_params (args, mapping) arrays)
      in
      in_fn "" (fun () ->
          assume_invariant fd.sg mapping;
          let assume ?positive c =
            let fact = constr_value ?positive mapping c in
            Option.iter
              (fun r -> required_divides := r :: !required_divides)
              (divides_args fact);
            learn fact
          in
          required_divides := [];
          divides_seen := [];
          List.iter (fun c -> assume c) fd.sg.requires;
          (* callers prove an inferred a % b == 0's divisor positive *)
          List.iter (assume ~positive:(fun _ -> true)) fd.sg.inferred;
          if Z3utils.check [] = Z3.Solver.UNSATISFIABLE then
            raise (TypeError "the requires clauses are contradictory"));
      let var_mapping, _, _ = mapping in
      let at_least k e = Z3.Arithmetic.mk_ge Z3utils.ctx e (mk_int_numeral k) in
      let int_params =
        List.filter_map
          (function
            | name, SymInt v
              when List.assoc_opt name fd.sg.params = Some TypeInt ->
                Some (name, Z3utils.mk_int v)
            | _ -> None)
          args
      in
      let facts k named =
        List.map (fun (x, e) -> (at_least k e, Le (Int k, Id x))) named
      in
      (* the largest value in an array, x.max(), is no size: it's -1 if the
         caller doesn't know it, which mustn't be an error *)
      let sizes =
        List.filter (fun (x, _) -> not (String.contains x '(')) int_params
      in
      let candidates =
        facts 1 (StringMap.bindings var_mapping) @ facts 1 sizes @ facts 0 sizes
      in
      let names =
        List.map
          (fun (x, v) -> (Id x, v))
          (int_params
          @ List.filter
              (fun (x, _) -> not (List.mem_assoc x int_params))
              (StringMap.bindings var_mapping))
      in
      let inf =
        {
          candidates;
          inferred = [];
          names;
          known = Hashtbl.create 16;
          bounds = [];
          relations = [];
          passed = [];
          path = [];
          returned = [];
          values = None;
        }
      in
      if infer then (
        inference := Some inf;
        naming := Some inf;
        (* arithmetic in the signature's shapes *)
        let rec arrays_of = function
          | Nparray l | TypeShape l -> [ l ]
          | TypeOptional t -> arrays_of t
          | TypeTuple ts -> List.concat_map arrays_of ts
          | TypeInt | TypeLiteralInt _ | IntExpr _ -> []
        in
        let value x = Result.to_option (expr_of_dim (Id x) mapping) in
        List.iter
          (List.iter (function
            | (Add _ | Sub _ | Mul _ | Div _) as e -> name_value value e None
            | _ -> ()))
          (List.concat_map arrays_of (fd.sg.ret :: List.map snd fd.sg.params)));
      Fun.protect
        ~finally:(fun () ->
          inference := None;
          naming := None;
          pending_sizes := StringSet.empty)
        (fun () ->
          let after =
            Derivation.of_function fd.name @@ fun () ->
            Z3utils.scoped (fun () ->
                walk
                  (StringMap.of_seq (List.to_seq args))
                  (check_args_signature fd.sg.params)
                  mapping fd.body)
          in
          if after <> None then
            in_fn "" (fun () -> raise (TypeError "missing return"));
          if infer then (
            keep_inferred [];
            let already = function
              | When _ as c -> (
                  match constr_expr c mapping with
                  | Ok e -> Z3utils.at_once e
                  | Error _ -> false)
              | _ -> false
            in
            let passes =
              List.filter (fun c -> not (already c)) (news inf fd.sg)
            in
            (* a caller has to be able to state them, given what's asserted *)
            List.iter
              (fun c ->
                match constr_expr c mapping with
                | Ok e -> assume_constr c e
                | Error _ -> ())
              fd.sg.ensures;
            let stated e =
              size_of_constr (Eq (e, Int 0)) <= max_fact
              && Result.is_ok (expr_of_dim e mapping)
            in
            let values =
              List.map
                (function Some (e, _) when stated e -> Some e | _ -> None)
                (Option.value ~default:[] inf.values)
            in
            (List.rev inf.inferred, passes, values))
          else ([], [], [])))

let check_fundef (env : (string * callee) list) (fd : fundef) : unit =
  ignore (check_body ~infer:false env fd)

(* the preconditions fd's body needs, beyond its requires, what the calls it
   always makes assert (see passes), and the values of the ints it returns (see
   with_values) *)
let infer_facts (env : (string * callee) list) (fd : fundef) :
    constr list * constr list * entry option list =
  check_body ~infer:true env fd

let infer_requires env fd =
  let requires, _, _ = infer_facts env fd in
  requires

(* check functions in order; each may call the ones before it *)
let check_program (env : (string * callee) list) (fds : fundef list) : unit =
  ignore
    (List.fold_left
       (fun env fd ->
         check_fundef env fd;
         (fd.name, Sig fd.sg) :: env)
       env fds)
