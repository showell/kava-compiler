(* B, the item loan `f(lent xs[k])` (docs/ITEM_LOANS.md, part B):
   ownership_loans.mli says what it checks. *)

open Ownership_paths

let fact why = Refusal_kinds.said Fact_left_out why
let unbuilt why = Refusal_kinds.said Unbuilt why
let wrong why = Refusal_kinds.said Wrong why

(* A loan's path: its root's name and variable, its item reads' places
   (each `[`), or why it is no path. *)
type path = { root_name : string; root_slot : Ast.slot; root_at : Lexer.source_position; reads : Lexer.source_position list }
type parsed = Path of path | Optional_read | Map_read | Other

let parsed (code : Ast.expression) : parsed =
  let rec down (code : Ast.expression) reads =
    match code with
    | Name (name, slot, at) -> Path { root_name = name; root_slot = slot; root_at = at; reads }
    | Member { receiver; _ } -> down receiver reads
    | Index { receiver; position; _ } -> down receiver (position :: reads)
    | Optional_index _ | Optional_member _ -> Optional_read
    | Chain inner -> ( match down inner reads with Path _ -> Optional_read | other -> other)
    | Call { callee = Member { key = "get"; _ }; _ } -> Map_read
    | _ -> Other
  in
  down code []

(* Whether a path reaches a scalar, by its root's declared or held type:
   lending one is C's D2, in the type rules, not a loan. *)
let is_scalar_path (code : Ast.expression) (flow : flow) : bool =
  let rec shape (code : Ast.expression) : Kava_types.shape option =
    match code with
    | Name (_, slot, _) -> (
      match Ownership_names.variable slot with
      | Some binding -> ( match tracked flow.path binding with Some held when held.shape <> None -> held.shape | _ -> declared_shape flow.walk binding)
      | None -> None)
    | Member { receiver; key; _ } -> Ownership_holds.reached_shape (shape receiver) (Field key)
    | Index { receiver; _ } -> Ownership_holds.reached_shape (shape receiver) Item
    | _ -> None
  in
  Ownership_holds.is_value (shape code)

(* Where an argument's text starts, through optional links too, so its
   written hold can be read there. *)
let rec start_place (code : Ast.expression) : Lexer.source_position option =
  match code with
  | Name (_, _, at) | New (_, _, at) -> Some at
  | Member { receiver; _ } | Index { receiver; _ } | Optional_member { receiver; _ } | Optional_index { receiver; _ } -> start_place receiver
  | Call { callee; _ } | Optional_call { callee; _ } -> start_place callee
  | Chain inner -> start_place inner
  | _ -> None

let element_code (element : Ast.element) = match element with Single code | Spread (code, _) -> code

let loan_met ~(callee : Ast.expression) ~(arguments : Ast.element list) (flow : flow) =
  let callee_name () = Expression_text.spelling callee in
  (* The first spread's number (max_int for none), found once: whether a
     spread comes before an argument is then one comparison, not a scan of
     the arguments before it at each argument. *)
  let first_spread =
    let rec from number = function [] -> max_int | Ast.Spread _ :: _ -> number | Ast.Single _ :: rest -> from (number + 1) rest in
    from 0 arguments
  in
  List.iteri
    (fun number (argument : Ast.element) ->
      match argument with
      | Spread _ -> ()
      | Single tree -> (
        match start_place tree with
        | None -> ()
        | Some place -> (
          let hold = Ownership_names.argument_hold flow.walk place in
          let parameter = Ownership_handlings.parameter ~callee ~number flow in
          match (hold, parsed tree) with
          (* An item read passed bare to a `lent` parameter: the type rules'
             refusal there says to lend it (R1). *)
          | Shared, Path { reads = _ :: _ as reads; _ } -> (
            match parameter with
            | Some { hold = Lent; _ } -> List.iter (fun (read : Lexer.source_position) -> add_bare_item flow.walk read.offset) reads
            | _ -> ())
          | Lent, Optional_read -> Ownership_names.refuse place (wrong (Printf.sprintf "`lent %s` reads its array with `?.`: write `lent xs[k]`, since a typed array is never `undefined`" (Expression_text.spelling tree)))
          | Lent, Map_read ->
            Ownership_names.refuse place
              (unbuilt (Printf.sprintf "`lent %s` lends a Map's value, which kava can't lend yet: lend the Map (`lent m`) and pass the key" (Expression_text.spelling tree)))
          | Lent, Path { reads; root_name; root_slot; root_at } when (match tree with Name _ -> false | _ -> true) && not (is_scalar_path tree flow) ->
            let text = Expression_text.spelling tree in
            let lent_text = "`lent " ^ text ^ "`" in
            let is_item_loan : bool = reads <> [] in
            (* Check 1: the root is held by the calling function (R2, R10). *)
            let variable = Ownership_names.variable root_slot in
            let held = Option.bind variable (tracked flow.path) in
            let is_loop_item : bool = match variable with Some binding -> loop_item flow.walk binding <> None | None -> false in
            let is_own (tracked : tracked) : bool = tracked.owner = flow.walk.function_scope in
            (match held with
             | Some ({ mode = Owned | Owned_const | In_out | Lent_parameter; _ } as tracked) when is_own tracked -> ()
             | _ when is_loop_item -> ()
             | Some ({ mode = Part container; _ } as tracked) when is_own tracked ->
               Ownership_names.refuse root_at
                 (unbuilt
                    (Printf.sprintf "`%s` is a callback's item of `%s`, which kava can't lend from yet: loop by index, `f(lent %s[i]...)`" root_name container.name container.name))
             | Some tracked when not (is_own tracked) ->
               Ownership_names.refuse root_at
                 (fact (Printf.sprintf "%s reaches into `%s`, which isn't this function's: pass it to this function as a `lent` or `inout` parameter" lent_text root_name))
             | _ -> (
               match variable with
               | Some binding when is_parameter flow.walk binding ->
                 Ownership_names.refuse root_at
                   (fact
                      (Printf.sprintf "%s reaches into `%s`, which isn't held, so nothing keeps it unchanged during the call: take it as `lent %s` (`inout %s` if this function changes it)"
                         lent_text root_name root_name root_name))
               | Some _ ->
                 Ownership_names.refuse root_at
                   (fact (Printf.sprintf "%s reaches into `%s`, which isn't held, so nothing keeps it unchanged during the call: declare it `own const %s` with a new value" lent_text root_name root_name))
               | None ->
                 Ownership_names.refuse root_at
                   (fact (Printf.sprintf "%s reaches into `%s`, which isn't this function's: pass it to this function as a `lent` or `inout` parameter" lent_text root_name))));
            if is_item_loan then begin
              (* R7: only a declared function's parameter takes a loan. *)
              let declared = match callee with Name (_, slot, _) -> Option.bind (Ownership_names.variable slot) (Ownership_paths.callee flow.walk) | _ -> None in
              if declared = None then
                Ownership_names.refuse place (unbuilt (Printf.sprintf "%s goes to `%s`, and only a declared function's `lent` parameter takes a loan of an item yet: call a declared function whose parameter is `lent`" lent_text (callee_name ())));
              (* Check 3: the parameter is `lent` (R3, R3o, R3i). *)
              let root_is_lent : bool = match held with Some { mode = Lent_parameter; _ } -> true | _ -> false in
              (match parameter with
               | Some { hold = Lent; _ } -> ()
               | Some { hold = Owned; callee = called; name } ->
                 Ownership_names.refuse place
                   (wrong
                      (if root_is_lent then
                         Printf.sprintf "`%s`'s parameter `%s` takes what it is given, and %s only lends it: take `%s` as `inout` in this function, then take the item out (`%s.take(k)`)" called name lent_text root_name root_name
                       else Printf.sprintf "`%s`'s parameter `%s` takes what it is given, and %s only lends it: take the item out, `%s.take(k)`" called name lent_text root_name))
               | Some { hold = In_out; callee = called; name } ->
                 Ownership_names.refuse place
                   (unbuilt
                      (if root_is_lent then
                         Printf.sprintf "`%s`'s parameter `%s` changes what it is lent, and an item can't be lent for change yet: take `%s` as `inout` here, then pass it and the index" called name root_name
                       else Printf.sprintf "`%s`'s parameter `%s` changes what it is lent, and an item can't be lent for change yet: pass `inout %s` and the index" called name root_name))
               | Some { hold = Shared; callee = called; name } ->
                 Ownership_names.refuse place (fact (Printf.sprintf "`%s`'s parameter `%s` isn't `lent`, so it may keep `%s`: declare it `lent %s`" called name text name))
               | None ->
                 Ownership_names.refuse place
                   (wrong (Printf.sprintf "%s goes to `%s` where it takes no parameter (an extra argument, or a rest one): pass it to a `lent` parameter" lent_text (callee_name ()))));
              (* A spread before the loan moves it to a parameter no one can name. *)
              if first_spread < number then
                Ownership_names.refuse place
                  (wrong (Printf.sprintf "%s comes after a spread argument, so the parameter it goes to isn't known: pass the loan before the spread, or the spread's items one by one" lent_text));
              (* Check 4, the freeze: nothing else in the call changes the root (R4). *)
              (match variable with
               | Some root ->
                 let others =
                   Ast.Expression callee
                   :: List.filteri (fun other _ -> other <> number) (Long_lists.map (fun element -> Ast.Expression (element_code element)) arguments)
                 in
                 let keys = Ast.Expression tree in
                 let changes = Ownership_freeze.changes ~frozen:(root, []) ~judged:(Ownership_freeze.through_items (Ownership_freeze.flow_judged flow) flow) (keys :: others) in
                 (* The root, or an item of it (A2's root counting). *)
                 let names_root (code : Ast.expression) : bool =
                   match code with
                   | Name (_, slot, _) -> (
                     match Ownership_names.variable slot with
                     | Some binding -> List.exists (fun (each, _) -> Binding.compare each root = 0) (Ownership_handlings.item_chain binding flow)
                     | None -> false)
                   | _ -> false
                 in
                 let reassigned = ref None and captured = ref None in
                 Tree_nodes.iter
                   (fun node ->
                     match node with
                     | An_expression (Assign { target = To_name (_, slot, _); position; _ }) when names_root (Name (root_name, slot, position)) -> if !reassigned = None then reassigned := Some position
                     | An_expression (Function definition) ->
                       Tree_nodes.iter
                         (fun inner -> match inner with An_expression (Name _ as named) when names_root named && !captured = None -> captured := Some definition.position | _ -> ())
                         definition.statements
                     | _ -> ())
                   (keys :: others);
                 let refused at what =
                   Ownership_names.refuse at
                     (wrong (Printf.sprintf "%s lends `%s` to this call, and %s would change it during the call: make the change in a statement of its own, before or after the call" lent_text root_name what))
                 in
                 (* The call's own arguments: the root passed `inout` or `own`. *)
                 List.iteri
                   (fun other (element : Ast.element) ->
                     match element with
                     | Single (Name (name, slot, at)) when other <> number && names_root (Name (name, slot, at)) -> (
                       match Ownership_names.argument_hold flow.walk at with
                       | In_out -> refused at ("`inout " ^ name ^ "`")
                       | Owned -> refused at ("`own " ^ name ^ "`")
                       | Shared | Lent -> ())
                     | _ -> ())
                   arguments;
                 (match changes with change :: _ -> refused change.at change.what | [] -> ());
                 (match !reassigned with Some at -> refused at ("giving `" ^ root_name ^ "` a new value") | None -> ());
                 (match !captured with
                  | Some at ->
                    Ownership_names.refuse at
                      (wrong
                         (Printf.sprintf "%s lends `%s` to this call, and a closure in the call names it, so could change it during the call: read what the closure needs before the call, and pass that" lent_text root_name))
                  | None -> ())
               | None -> ());
              List.iter (fun (read : Lexer.source_position) -> add_loan flow.walk read.offset) reads
            end
          | _ -> ())))
    arguments
