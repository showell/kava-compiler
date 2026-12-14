(* The static rules on the reader's facts alone. Roc oracle: KavaRules'
   claims_measured, ghosts_kept_apart and enforced_only. *)

open Reader_facts

let refused (reader : Reader_facts.t) rule index why : ('a, Refusal.t) result =
  Error { Refusal.rule; why; position = (Tokens.get reader.tokens index).position }

let enforced_only (reader : Reader_facts.t) rule =
  (* One fold for the least index: a pick is replaced only by a strictly
     smaller one, so a tie keeps the first drafted, as the Roc's stable sort
     does (KavaRules.roc:266-275). *)
  let first =
    List.fold_left
      (fun first (draft : draft) -> match first with Some (kept : draft) when (kept.index :> int) <= (draft.index :> int) -> first | _ -> Some draft)
      None reader.drafted
  in
  match first with
  | None -> Ok ()
  | Some draft -> refused reader rule draft.index (Reader_facts.drafted_text draft.addition ^ " isn't enforced yet, so a program can't use it")

(* How a claim's size uses a name: by its length, by itself, or subtracted,
   a difference's smaller side. *)
type root_use = Length | Value | Subtracted

(* Each name a claim's size measures, and how, in the size's order. *)
let measured_roots (size : Claim_sizes.claim_size) =
  let measure_use (measure : Claim_sizes.measure) = match measure with Value -> Value | Length -> Length in
  List.rev
    (List.fold_left
       (fun roots (term : Claim_sizes.term) ->
         match term with
         | Plain atom -> (atom.root, measure_use atom.measure) :: roots
         | Difference { larger; smaller } -> (smaller, Subtracted) :: (larger.root, measure_use larger.measure) :: roots)
       [] size.terms)

(* Why a typed parameter's type doesn't fit the claim's use of it, or "". *)
let shape_fault (shape : Kava_types.shape) ~written ~root use =
  let is_number : bool = match shape with Number | Whole _ -> true | _ -> false in
  let is_lengthed : bool = match shape with Array_of _ | Text -> true | _ -> false in
  let measures = "a claim measures an array's or a string's length, or a number" in
  match use with
  | Length when is_lengthed -> ""
  | Length when is_number ->
    Printf.sprintf "the claim measures `%s.length`, but `%s` is %s, a number, which has no length: claim the number itself, `%s`" root root written root
  | Length -> Printf.sprintf "the claim measures `%s.length`, but `%s` is %s, whose `length` is no size: %s" root root written measures
  | (Value | Subtracted) when is_number -> ""
  | Value when is_lengthed ->
    Printf.sprintf "the claim measures `%s`, but `%s` is %s, which a size would read as a number made from its items: claim its length, `%s.length`" root root
      written root
  | Value -> Printf.sprintf "the claim measures `%s`, but `%s` is %s, which is no size: %s" root root written measures
  | Subtracted ->
    Printf.sprintf
      "the claim subtracts `%s`, but `%s` is %s: a difference's smaller side is a number its `requires` bounds: take it as a number parameter, `%s: i64`" root
      root written root

(* The names written inside a claimed function's pattern parameters: each
   name token from a pattern's first token up to its close. Gathered once a
   claim, at its first root no plain parameter names. *)
let destructured_names (reader : Reader_facts.t) (costed : costed) =
  let names = Hashtbl.create 16 in
  List.iter
    (fun (parameter : Check_texts.parameter) ->
      match parameter.name with
      | Named _ -> ()
      | Patterned ->
        let past = (Tokens.past_closing reader.tokens parameter.index :> int) in
        let at = ref parameter.index in
        while (!at :> int) < past do
          (match (Tokens.get reader.tokens !at).kind with Name name -> Hashtbl.replace names name () | _ -> ());
          at := Tokens.next !at
        done)
    costed.parameters;
  names

(* Why a name of a claim's size is no size of a typed parameter, or "" when
   it is one. *)
let root_fault (costed : costed) ~named ~(by_name : (string, Check_texts.parameter) Hashtbl.t) ~(destructured : unit -> (string, unit) Hashtbl.t) ~root use =
  let example = match use with Length -> Printf.sprintf "`%s: T[]` for an array of T, or `%s: string`" root root | Value | Subtracted -> Printf.sprintf "`%s: i64`" root in
  let said = if costed.is_result_said then "" else Printf.sprintf "; give %s its result's type too" named in
  match Hashtbl.find_opt by_name root with
  | None when Hashtbl.mem (destructured ()) root ->
    Printf.sprintf
      "the claim's size names `%s`, a field of a destructured parameter of %s: a claim's size comes from its function's typed parameters alone: take `%s` as a parameter of its own, %s, and claim it there%s"
      root named root example said
  | None ->
    Printf.sprintf
      "the claim's size names `%s`, which is no parameter of %s: a claim's size comes from its function's typed parameters alone: pass `%s` as a typed parameter, %s, and claim it there%s"
      root named root example said
  | Some { shape = Untyped; _ } ->
    Printf.sprintf "the claim's size names `%s`, a parameter of %s with no type, and a claim measures typed parameters alone: type it by what it holds, %s%s" root named example said
  | Some { shape = Typed { shape; written }; _ } -> shape_fault shape ~written ~root use

let claims_measured (reader : Reader_facts.t) =
  let drafted_first = List.fold_left (fun least (draft : draft) -> match least with Some i when i <= (draft.index :> int) -> least | _ -> Some (draft.index :> int)) None reader.drafted in
  let sized = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace sized name ()) reader.sized_functions;
  let unusable = "isn't enforced yet, so a program can't use it" in
  let rec claims (listed : costed list) =
    match listed with
    | [] -> Ok ()
    | costed :: rest -> (
      let refuse why =
        match drafted_first with
        | Some index when index < (costed.claim.cost_word :> int) -> enforced_only reader Claims
        | _ -> refused reader Claims costed.claim.cost_word why
      in
      let name = match costed.function_name with Some "" | None -> None | Some name -> Some name in
      let given_name = match costed.binding_name with Some "" | None -> None | Some bound -> Some bound in
      let named =
        match (name, given_name) with
        | Some name, _ -> "`" ^ name ^ "`"
        | None, Some bound -> "the function expression given to `" ^ bound ^ "`"
        | None, None -> "a function with no name"
      in
      let unbuilt = match costed.kind with Function -> None | Method -> Some "a method" | Constructor -> Some "a constructor" | Arrow -> Some "an arrow function" in
      match (unbuilt, name, given_name) with
      | Some unbuilt, _, _ -> refuse (Printf.sprintf "a `cost` claim on %s %s" unbuilt unusable)
      | None, None, Some bound -> refuse (Printf.sprintf "a `cost` claim on %s %s: declare it, `function %s(...)`" named unusable bound)
      | None, None, None -> refuse (Printf.sprintf "a `cost` claim on %s, which has no `size` generator, %s" named unusable)
      | None, Some name, _ when not (Hashtbl.mem sized name) -> refuse (Printf.sprintf "a `cost` claim on %s, which has no `size` generator, %s" named unusable)
      | None, Some _, _ -> (
        match costed.claim.over with
        | Constant -> claims rest
        | Over { size; _ } -> (
          let gathered = ref None in
          let destructured () = match !gathered with Some names -> names | None -> let names = destructured_names reader costed in gathered := Some names; names in
          (* The claimed function's named parameters, the first of a name
             kept, as the Roc's find_first: a table a claim, so a size of n
             roots over n parameters costs n lookups, not n². *)
          let by_name = Hashtbl.create 16 in
          List.iter
            (fun (parameter : Check_texts.parameter) ->
              match parameter.name with Named name when not (Hashtbl.mem by_name name) -> Hashtbl.add by_name name parameter | Named _ | Patterned -> ())
            costed.parameters;
          let faults = List.filter_map (fun (root, use) -> match root_fault costed ~named ~by_name ~destructured ~root use with "" -> None | fault -> Some fault) (measured_roots size) in
          match faults with fault :: _ -> refuse ("cost: " ^ fault) | [] -> claims rest)))
  in
  claims reader.cost_claims

let ghosts_kept_apart (reader : Reader_facts.t) =
  let set listed = let table = Hashtbl.create 16 in List.iter (fun name -> Hashtbl.replace table name ()) listed; table in
  let ghost_names = set reader.ghost_names and ghost_fields = set reader.ghost_fields in
  let broken (met : use) =
    let is_ghost : bool = Hashtbl.mem ghost_names met.name and is_ghost_field : bool = Hashtbl.mem ghost_fields met.name in
    let named = "`" ^ met.name ^ "`" in
    match (met.code, met.role) with
    | Ordinary, Bound when is_ghost -> Some (named ^ " is a ghost's name, and ordinary code may not declare it")
    | Ordinary, Field when is_ghost_field -> Some ("ordinary code may not read the ghost field " ^ named)
    | Ordinary, Field_written when is_ghost_field -> Some ("ordinary code may not write the ghost field " ^ named)
    | Ordinary, (Bound | Field | Field_written) -> None
    | Ordinary, _ when is_ghost -> Some ("ordinary code may not read or write the ghost " ^ named)
    | Ghostly, (Assigned | Updated) when not is_ghost -> Some ("a ghost may not write " ^ named ^ ", which is no ghost")
    | Ghostly, Field_written when not is_ghost_field -> Some ("a ghost may not write the field " ^ named ^ ", which is no ghost field")
    | _ -> None
  in
  let rec uses (listed : use list) = match listed with [] -> Ok () | met :: rest -> ( match broken met with Some why -> refused reader Ghosts met.index why | None -> uses rest) in
  uses reader.uses
