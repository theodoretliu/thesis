(* shapecheck [--derivation] [FILE]: check a program in the JSON IR (from FILE, or stdin) and
   print one result per function as JSON:
     {"results": [{"name": "f", "error": null | "message",
                   "inferred": ["n >= 0", ...], "assumed": [...],
                   "fails": null | "message",
                   "steps": n, "always": bool}, ...]}
   inferred lists the preconditions the checker added to f's signature, and
   assumed what it assumed of ints whose values it doesn't model. fails says
   which assert always stops the function, which isn't an error by itself. steps
   and always are only there with an error: how many statements were reached, and whether
   it's there whatever the function's arguments are, if it gets there. the
   exit code is 0 when everything checks, 1 when something doesn't, and 2 when
   the input isn't valid IR.
   with --derivation, the output also has the choices made in checking each
   body, for proofs/ to confirm (see derivation_json.ml) *)

open Numpy_checking
open Numpy_checking.Typing

type result = {
  name : string;
  error : string option;
  inferred : constr list;
  passes : constr list;
  returns : entry option list;
  assumed : constr list;
}

(* a fact about an Opaque int, which is named by its source, like int(p * n).
   no caller can prove it, so it's reported and not required *)
let rec is_assumption (c : constr) : bool =
  let rec entry = function
    | Id x -> String.contains x '('
    | Add (a, b) | Sub (a, b) | Mul (a, b) | Div (a, b) | Min (a, b) | Max (a, b)
      ->
        entry a || entry b
    | _ -> false
  in
  match c with
  | Eq (a, b) | Le (a, b) | Lt (a, b) -> entry a || entry b
  | When (c, c') -> is_assumption c || is_assumption c'
  | BroadcastsTo _ -> false

(* bodies may infer preconditions, which callers' bodies then have to prove,
   and may infer in turn. what the calls in a body assert is so for its callers
   too, one call further in each round. rounds repeat until nothing changes *)
let max_rounds = 20

(* what the rounds have found so far, by group: the requires that bodies infer,
   what their calls assert, and the values of the ints they return. a fact that
   a round no longer finds is lost, for good, so that the rounds end *)
type found = {
  requires : (string * constr list) list;
  passes : (string * constr list) list;
  returns : (string * entry option list) list;
  lost : (string * constr) list;
  unknown : (string * int) list; (* the ints whose values were lost *)
}

(* a constructor's requires, over a method's parameters: ints pairs the
   constructor's parameters with the method's. a fact about anything else
   (a spread, or a parameter that isn't an instance int) is dropped *)
let rename_constr (ints : (string * string) list) (c : constr) : constr option =
  let both mk f a b =
    match (f a, f b) with Some a, Some b -> Some (mk a b) | _ -> None
  in
  let rec entry = function
    | Id x -> Option.map (fun y -> Id y) (List.assoc_opt x ints)
    | Int i -> Some (Int i)
    | Add (a, b) -> both (fun a b -> Add (a, b)) entry a b
    | Sub (a, b) -> both (fun a b -> Sub (a, b)) entry a b
    | Mul (a, b) -> both (fun a b -> Mul (a, b)) entry a b
    | Div (a, b) -> both (fun a b -> Div (a, b)) entry a b
    | Min (a, b) -> both (fun a b -> Min (a, b)) entry a b
    | Max (a, b) -> both (fun a b -> Max (a, b)) entry a b
    | _ -> None
  in
  match c with
  | Eq (a, b) -> both (fun a b -> Eq (a, b)) entry a b
  | Le (a, b) -> both (fun a b -> Le (a, b)) entry a b
  | Lt (a, b) -> both (fun a b -> Lt (a, b)) entry a b
  | BroadcastsTo _ | When _ -> None

(* what the frontend says of a case at the start of its body: tests of the
   settings that make it *)
let rec conditions_of : stmt list -> (constr * bool) list = function
  | At (_, _, Assert c) :: rest -> fst (tests_of c true) @ conditions_of rest
  | At (_, _, Assume _) :: rest -> conditions_of rest
  | _ -> []

let check_all ({ env; items } : Ir_json.program) : result list =
  let error_of f =
    match f () with
    | x -> Ok x
    | exception (TypeError m | KindError m) -> Error m
  in
  let sigs = function Sig sg -> [ sg ] | Overloads sgs -> sgs in
  (* library signatures are only kind-checked at a call, so check them all *)
  let stub_results =
    List.filter_map
      (fun ({ name; callee; _ } : Ir_json.lib) ->
        match error_of (fun () -> List.iter check_signature (sigs callee)) with
        | Ok () -> None
        | Error m ->
            Some
              {
                name;
                error = Some ("in stub " ^ name ^ ": " ^ m);
                inferred = [];
                passes = [];
                returns = [];
                assumed = [];
              })
      env
  in
  (* the cases of a function share its signature, so what one infers is a
     requires of them all: inferred requires are kept per group *)
  let group_of name =
    match
      List.find_opt (fun ({ fd; _ } : Ir_json.item) -> fd.name = name) items
    with
    | Some { group = Some g; _ } -> g
    | _ -> name
  in
  let of_group facts name =
    Option.value ~default:[] (List.assoc_opt (group_of name) facts)
  in
  let with_found found (fd : fundef) =
    {
      fd with
      sg =
        {
          fd.sg with
          inferred = fd.sg.inferred @ of_group found.requires fd.name;
          passes = of_group found.passes fd.name;
          ret = with_values fd.sg.ret (of_group found.returns fd.name);
        };
    }
  in
  (* what a constructor guarantees about its ints: its requires, including
     those inferred so far, then its ensures (asserts in __init__, and in what
     it calls), which may need the requires to be stated *)
  let guarantees_of found name =
    match
      List.find_opt (fun ({ fd; _ } : Ir_json.item) -> fd.name = name) items
    with
    | Some { fd; _ } ->
        fd.sg.requires
        @ of_group found.requires name
        @ fd.sg.ensures @ of_group found.passes name
    | None -> (
        match
          List.find_opt (fun ({ name = n; _ } : Ir_json.lib) -> n = name) env
        with
        | Some { callee = Sig sg; _ } -> sg.requires @ sg.ensures
        | _ -> [])
  in
  (* every instance was built by its constructor, so it satisfies what the
     constructor guarantees *)
  let with_invariant found instances (sg : signature) =
    let facts =
      List.concat_map
        (fun ({ init; ints } : Ir_json.instance) ->
          List.filter_map (rename_constr ints) (guarantees_of found init))
        instances
    in
    { sg with invariant = sg.invariant @ facts }
  in
  let lib_callee found ({ name; callee; lib_instances } : Ir_json.lib) =
    let resolve = with_invariant found lib_instances in
    ( name,
      match callee with
      | Sig sg -> Sig (resolve sg)
      | Overloads sgs -> Overloads (List.map resolve sgs) )
  in
  (* a round only checks again what may have changed since the last: a function
     whose signature, or that of something it calls, has other requires *)
  let known = Hashtbl.create 16 in
  let reuse ~infer env (fd : fundef) check =
    let same (f, callee) = f = fd.name || List.assoc_opt f env = callee in
    match Hashtbl.find_opt known (infer, fd.name) with
    | Some (fd', callees, result) when fd' = fd && List.for_all same callees ->
        result
    | _ ->
        Hashtbl.reset looked_up;
        let result = check () in
        let callees = List.of_seq (Hashtbl.to_seq looked_up) in
        Hashtbl.replace known (infer, fd.name) (fd, callees, result);
        result
  in
  (* every function sees every signature, as Python resolves calls when they
     run: callers depend only on signatures, so order doesn't matter. only
     the functions only selects are checked *)
  let check_round ~infer ~only found =
    let fds =
      List.map
        (fun ({ fd; checked; instances } : Ir_json.item) ->
          let fd = with_found found fd in
          ({ fd with sg = with_invariant found instances fd.sg }, checked))
        items
    in
    let env =
      List.map (fun ((fd : fundef), _) -> (fd.name, Sig fd.sg)) fds
      @ List.map (lib_callee found) env
    in
    List.filter_map
      (fun ((fd : fundef), checked) ->
        let in_fn f () =
          try f ()
          with KindError m -> raise (KindError ("in " ^ fd.name ^ ": " ^ m))
        in
        (* a bug in the checker is an error in what it was checking, and the
           others are still checked *)
        let guarded f () =
          try f () with
          | (TypeError _ | KindError _) as e -> raise e
          | (Invalid_argument _ | Not_found | Failure _ | Z3.Error _) as e ->
              raise
                (TypeError
                   (Printf.sprintf "in %s: the checker itself failed (%s)"
                      fd.name (Printexc.to_string e)))
        in
        if not (only fd.name) then None
        else
          Some
            ( fd.name,
              reuse ~infer env fd @@ fun () ->
              error_of
              @@ guarded
                   (if not checked then
                      in_fn (fun () ->
                          check_signature fd.sg;
                          ([], [], []))
                    else if infer then fun () -> infer_facts env fd
                    else fun () ->
                      check_fundef env fd;
                      ([], [], [])) ))
      fds
  in
  let is_checked =
    let names =
      List.filter_map
        (fun ({ fd; checked; _ } : Ir_json.item) ->
          if checked then Some fd.name else None)
        items
    in
    fun name -> List.mem name names
  in
  (* what the calls in the cases of a group assert *)
  let passes_of found results =
    let add l (name, r) =
      match
        List.find_opt (fun ({ fd; _ } : Ir_json.item) -> fd.name = name) items
      with
      | Some { fd; checked = true; _ } ->
          let g = group_of name in
          let cs = match r with Ok (_, cs, _) -> cs | Error _ -> [] in
          let cases = Option.value ~default:[] (List.assoc_opt g l) in
          (g, cases @ [ (conditions_of fd.body, cs) ]) :: List.remove_assoc g l
      | _ -> l
    in
    List.filter_map
      (fun (g, cases) ->
        match
          List.filter (fun c -> not (List.mem (g, c) found.lost)) (common cases)
        with
        | [] -> None
        | cs -> Some (g, cs))
      (List.fold_left add [] results)
    |> List.sort compare
  in
  (* the ints that every case of a group returns the same values for *)
  let returns_of found results =
    let add l (name, r) =
      if not (is_checked name) then l
      else
        let g = group_of name in
        let values =
          match r with
          | Ok (_, _, vs) ->
              List.mapi
                (fun i v -> if List.mem (g, i) found.unknown then None else v)
                vs
          | Error _ -> []
        in
        match List.assoc_opt g l with
        | None -> (g, values) :: l
        | Some known ->
            let both =
              if List.compare_lengths known values <> 0 then []
              else List.map2 (fun a b -> if a = b then a else None) known values
            in
            (g, both) :: List.remove_assoc g l
    in
    List.filter
      (fun (_, vs) -> List.exists Option.is_some vs)
      (List.fold_left add [] results)
    |> List.sort compare
  in
  (* what calls assert is settled first: a body needn't require of its callers
     what its own calls check. passing is off if that takes too many rounds *)
  let rec rounds ?(passing = true) ~only found n =
    let results = check_round ~infer:true ~only found in
    let fresh =
      List.filter_map
        (function
          | name, Ok (cs, _, _) -> (
              match List.filter (fun c -> not (is_assumption c)) cs with
              | [] -> None
              | cs -> Some (group_of name, cs))
          | _ -> None)
        results
    in
    let passes = if passing then passes_of found results else [] in
    let returns = if passing then returns_of found results else [] in
    if passes <> found.passes || returns <> found.returns then
      let now g = Option.value ~default:[] (List.assoc_opt g passes) in
      let lost =
        List.concat_map
          (fun (g, cs) ->
            List.filter_map
              (fun c -> if List.mem c (now g) then None else Some (g, c))
              cs)
          found.passes
      in
      let unknown =
        List.concat_map
          (fun (g, vs) ->
            let now = Option.value ~default:[] (List.assoc_opt g returns) in
            let gone i v = Option.is_some v && List.nth_opt now i <> Some v in
            List.mapi (fun i v -> if gone i v then [ (g, i) ] else []) vs
            |> List.concat)
          found.returns
      in
      if n >= max_rounds then
        rounds ~passing:false ~only { found with passes = []; returns = [] } 1
      else
        rounds ~only
          {
            found with
            passes;
            returns;
            lost = lost @ found.lost;
            unknown = unknown @ found.unknown;
          }
          (n + 1)
    else if fresh = [] then (results, found)
    else
      (* several cases of a group may infer the same fact in a round *)
      let add known cs =
        List.fold_left
          (fun acc c ->
            match c with
            | _ when List.mem c acc -> acc
            (* n >= 1 replaces n >= 0 *)
            | Le (Int 0, x) when List.mem (Le (Int 1, x)) acc -> acc
            | Le (Int 1, x) -> List.filter (( <> ) (Le (Int 0, x))) acc @ [ c ]
            | _ -> acc @ [ c ])
          known cs
      in
      let requires =
        List.fold_left
          (fun requires (g, cs) ->
            let known = Option.value ~default:[] (List.assoc_opt g requires) in
            (g, add known cs) :: List.remove_assoc g requires)
          found.requires fresh
      in
      if n < max_rounds then
        rounds ~passing ~only { found with requires } (n + 1)
      else if passing then
        rounds ~passing:false ~only { found with passes = []; returns = [] } 1
      else
        (* the last round's bodies assumed facts their callers didn't see *)
        let found = { found with requires } in
        (check_round ~infer:false ~only found, found)
  in
  (* constructors first: what they infer is their instances' invariant, so a
     method can assume it instead of inferring it as a requires of its own *)
  let inits =
    List.concat_map
      (fun ({ instances; _ } : Ir_json.item) ->
        List.map (fun ({ init; _ } : Ir_json.instance) -> init) instances)
      items
  in
  let _, seed =
    rounds
      ~only:(fun name -> List.mem (group_of name) inits)
      { requires = []; passes = []; returns = []; lost = []; unknown = [] }
      1
  in
  let results, found = rounds ~only:(fun _ -> true) seed 1 in
  stub_results
  @ List.map
      (fun (name, r) ->
        {
          name;
          error = (match r with Ok _ -> None | Error m -> Some m);
          inferred = of_group found.requires name;
          passes = of_group found.passes name;
          returns = of_group found.returns name;
          assumed =
            (match r with
            | Ok (cs, _, _) -> List.filter is_assumption cs
            | _ -> []);
        })
      results

let () =
  let args =
    match List.tl (Array.to_list Sys.argv) with
    | "--derivation" :: args ->
        Derivation.on := true;
        args
    | args -> args
  in
  let input =
    match args with
    | [] | [ "-" ] -> In_channel.input_all stdin
    | [ file ] -> In_channel.with_open_bin file In_channel.input_all
    | _ ->
        prerr_endline "usage: shapecheck [--derivation] [FILE]";
        exit 2
  in
  match Ir_json.program (Yojson.Safe.from_string input) with
  | exception (Ir_json.Bad_ir m | Yojson.Json_error m) ->
      prerr_endline ("shapecheck: invalid IR: " ^ m);
      exit 2
  | program ->
      let results = check_all program in
      let derivation =
        if !Derivation.on then
          [
            ( "derivation",
              `List
                (List.map
                   (fun { name; error; inferred; passes; returns; assumed } ->
                     Derivation_json.claim name ~ok:(error = None) inferred
                       passes returns
                       (List.map string_of_inferred assumed))
                   results) );
          ]
        else []
      in
      let json =
        `Assoc
          ([
             ( "results",
               `List
                 (List.map
                    (fun { name; error; inferred; assumed; _ } ->
                      let facts cs =
                        `List
                          (List.map
                             (fun c -> `String (string_of_inferred c))
                             cs)
                      in
                      let steps, always =
                        Option.value ~default:(0, None)
                          (Hashtbl.find_opt stopped name)
                      in
                      let reached =
                        match error with
                        | None -> []
                        | Some e ->
                            let ends m = String.ends_with ~suffix:m e in
                            [
                              ("steps", `Int steps);
                              ( "always",
                                `Bool
                                  (Option.fold ~none:false ~some:ends always) );
                            ]
                      in
                      let message = function
                        | Some m -> `String m
                        | None -> `Null
                      in
                      `Assoc
                        ([
                           ("name", `String name);
                           ("error", message error);
                           ("inferred", facts inferred);
                           ("assumed", facts assumed);
                           ("fails", message (Hashtbl.find_opt failing name));
                         ]
                        @ reached))
                    results) );
           ]
          @ derivation)
      in
      print_endline (Yojson.Safe.pretty_to_string json);
      exit (if List.exists (fun r -> r.error <> None) results then 1 else 0)
