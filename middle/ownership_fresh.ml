(* A1's allow-list (docs/ITEM_LOANS.md, "A1. Anything put into a held
   value is new"): ownership_fresh.mli says what each part is. *)

open Ownership_paths

(* Every method name of an Array, a Map, a Set, a string and an Object
   (ECMAScript 2025's, and kava's `take`): a program's method of one of
   these names is no proof its answer is new, since the call may be the
   builtin's (a Map's `set` and a Set's `add` answer their receiver), so
   rule 7 fails closed on them. *)
let builtin_methods =
  [ "add"; "at"; "charAt"; "charCodeAt"; "clear"; "codePointAt"; "concat"; "copyWithin"; "delete"; "difference"; "endsWith"; "entries";
    "every"; "fill"; "filter"; "find"; "findIndex"; "findLast"; "findLastIndex"; "flat"; "flatMap"; "forEach"; "get"; "has";
    "hasOwnProperty"; "includes"; "indexOf"; "intersection"; "isDisjointFrom"; "isPrototypeOf"; "isSubsetOf"; "isSupersetOf";
    "isWellFormed"; "join"; "keys"; "lastIndexOf"; "localeCompare"; "map"; "match"; "matchAll"; "normalize"; "padEnd"; "padStart"; "pop";
    "propertyIsEnumerable"; "push"; "reduce"; "reduceRight"; "repeat"; "replace"; "replaceAll"; "reverse"; "search"; "set"; "shift";
    "slice"; "some"; "sort"; "splice"; "split"; "startsWith"; "substring"; "symmetricDifference"; "take"; "toLocaleLowerCase";
    "toLocaleString"; "toLocaleUpperCase"; "toLowerCase"; "toReversed"; "toSorted"; "toSpliced"; "toString"; "toUpperCase";
    "toWellFormed"; "trim"; "trimEnd"; "trimStart"; "union"; "unshift"; "valueOf"; "values"; "with" ]

(* Rule 5's copies, whose answer is new when its items are scalars. *)
let is_copying_method name : bool =
  match name with "slice" | "filter" | "concat" | "map" | "flatMap" | "toSorted" | "toReversed" -> true | _ -> false

(* Rule 8's methods, whose answer an owned array may be given back. *)
let is_keeping_method name : bool = match name with "filter" | "slice" | "toSorted" | "toReversed" -> true | _ -> false

let is_value shape : bool = Ownership_holds.is_value shape

(* Whether a type's values hold a part that can change beneath their top:
   an array of what can change, a record with a field that can, a Map of
   such values, an instance. T5 judges a loan of such a value. *)
let is_deep (shape : Kava_types.shape option) : bool =
  let changes inner = not (is_value (Some inner)) in
  match shape with
  | Some (Array_of item) -> changes item
  | Some (Record fields) -> List.exists (fun (_, field) -> changes field) fields
  | Some (Map_of (_, value)) -> changes value
  | Some (Instance _) -> true
  | _ -> false

(* Whether a type is an array, a Set or a Map whose items are scalars, so a
   copy of one shares nothing. *)
let is_of_scalars (shape : Kava_types.shape option) : bool =
  match shape with
  | Some (Array_of item) -> is_value (Some item)
  | Some (Set_of _) -> true
  | Some (Map_of (_, value)) -> is_value (Some value)
  | _ -> false

let fact why = Refusal_kinds.said Fact_left_out why
let wrong why = Refusal_kinds.said Wrong why
let unbuilt why = Refusal_kinds.said Unbuilt why

(* What a callback written in place as a call's first argument gives, when
   its body is one `return` (an arrow's expression body included). *)
let callback_answer (arguments : Ast.element list) =
  match arguments with
  | Single (Function definition) :: _ -> ( match definition.statements with [ Return made ] -> Some made | _ -> None)
  | _ -> None

type refused = { at : Lexer.source_position option; why : string }

(* Whether a method call's receiver is a builtin's (an array, a string, a
   Map or a Set), so a builtin's rule for the method's name holds: by the
   receiver's type where kava knows it, else only when no class or object
   literal of the program writes a method of that name. *)
let receiver_shape (receiver : Ast.expression) (flow : flow) : Kava_types.shape option =
    match receiver with
    | Array_lit _ -> Some (Array_of Number)
    | Text _ | Template _ -> Some Text
    | Name (_, slot, _) -> (
      match Ownership_names.variable slot with
      | Some binding -> (
        match tracked flow.path binding with Some held when held.shape <> None -> held.shape | _ -> declared_shape flow.walk binding)
      | None -> None)
    | _ -> ( match Ownership_holds.held receiver flow with Some reached -> reached.shape | None -> None)

let is_builtin_receiver (receiver : Ast.expression) method_name (flow : flow) : bool =
  match receiver_shape receiver flow with
  | Some (Array_of _ | Text | Map_of _ | Set_of _) -> true
  | Some _ -> false
  | None -> not (Ownership_classes.is_program_method (classes flow.walk) method_name)

(* Why [code], put where a value of [shape] goes, is not new; None when it
   is. [into] names the place for the message. *)
let rec shared_refusal ?given_back ?lending (code : Ast.expression) (shape : Kava_types.shape option) ~into (flow : flow) : refused option =
  let is_given_back (receiver : Ast.expression) : bool =
    match (receiver, given_back) with
    | Name (_, slot, _), Some owner -> ( match Ownership_names.variable slot with Some binding -> Binding.compare binding owner = 0 | None -> false)
    | _ -> false
  in
  if is_value shape then None
  else
    let text () = Expression_text.spelling code in
    let placed why = Some { at = Ownership_holds.first_place code; why } in
    let unseen () =
      placed
        (fact
           (Printf.sprintf "`%s` isn't a value kava can see is new, so %s could share it: build a new value here, or call a declared function whose result is `own`"
              (text ()) into))
    in
    let part_of_plain () =
      placed (fact (Printf.sprintf "`%s` is part of a value that isn't held, so %s would share it: build a new value from its fields" (text ()) into))
    in
    let item_shape : Kava_types.shape option = match shape with Some (Array_of item) -> Some item | _ -> None in
    let first_found items each = List.fold_left (fun found item -> match found with Some _ -> found | None -> each item) None items in
    match code with
    | Name (name, slot, _) -> named ?lending code name slot shape ~into flow
    | Array_lit (items, _) ->
      first_found items (fun (element : Ast.element) ->
          match element with
          | Single item -> shared_refusal item item_shape ~into flow
          | Spread (spread, spread_at) ->
            if is_value item_shape then None
            else
              Some
                { at = Some spread_at;
                  why =
                    wrong
                      (Printf.sprintf "`...%s` copies items that can change, so %s would share them: build a new value from each"
                         (Expression_text.spelling spread) into) })
    | Object_lit (parts, _) ->
      let fields = match shape with Some (Record fields) -> Some fields | _ -> None in
      first_found parts (fun (part : Ast.object_part) ->
          match part with
          | Field { key; value } ->
            let field_shape = Option.bind fields (fun fields -> Option.map snd (List.find_opt (fun (name, _) -> name = key) fields)) in
            shared_refusal value field_shape ~into flow
          | Object_spread (spread, spread_at) -> (
            match fields with
            | Some fields when List.for_all (fun (_, field) -> is_value (Some field)) fields -> None
            | _ ->
              Some
                { at = Some spread_at;
                  why =
                    wrong
                      (Printf.sprintf "`...%s` copies fields that can change, so %s would share them: build the new record's fields out"
                         (Expression_text.spelling spread) into) }))
    | Conditional (_, yes, no) -> ( match shared_refusal yes shape ~into flow with Some refused -> Some refused | None -> shared_refusal no shape ~into flow)
    (* The left side of `&&` gives the value only when it is falsy, and
       every falsy value is a scalar. *)
    | Logical (And, _, right) -> shared_refusal right shape ~into flow
    | Logical (_, left, right) -> ( match shared_refusal left shape ~into flow with Some refused -> Some refused | None -> shared_refusal right shape ~into flow)
    | Call { callee = Member { receiver; key = "take"; _ }; _ } -> (
      match Ownership_holds.held receiver flow with Some _ -> None | None -> part_of_plain ())
    | Call { callee = Member { receiver = Name ("Array", Global _, _); key = "from"; _ }; arguments; _ } -> (
      match (callback_answer (List.filteri (fun i _ -> i > 0) arguments), item_shape) with
      | Some made, _ -> shared_refusal made item_shape ~into flow
      | _ -> if is_of_scalars shape then None else unseen ())
    | Call { callee = Member { receiver; key = "map"; _ }; arguments; _ } when is_builtin_receiver receiver "map" flow -> (
      match callback_answer arguments with
      | Some made -> shared_refusal made item_shape ~into flow
      | _ -> if is_of_scalars shape then None else unseen ())
    | Call { callee = Member { receiver; key; _ }; _ } when is_keeping_method key && is_given_back receiver && is_builtin_receiver receiver key flow -> None
    | Call { callee = Member { receiver; key; _ }; _ } when is_copying_method key && is_builtin_receiver receiver key flow ->
      if is_of_scalars shape then None else unseen ()
    (* An own method's answer is new only on a receiver known to be an
       instance of a class: a record's field may hold any function. *)
    | Call { callee = Member { receiver; key; _ }; _ } -> (
      match receiver_shape receiver flow with
      | Some (Instance _) when Ownership_classes.is_owned_method (classes flow.walk) key && not (List.mem key builtin_methods) -> None
      | _ -> unseen ())
    | Call { callee = Name (called, _, _); _ } | New (Name (called, _, _), _, _) when Ownership_classes.is_class (classes flow.walk) called ->
      if Ownership_classes.makes_new (classes flow.walk) called then None
      else
        placed
          (unbuilt
             (Printf.sprintf
                "`new %s(...)` may keep what it is given, since a field of `%s` can change and its constructor or a method may store into it, and an instance can't be declared new yet, so %s can't take it: keep the instance outside it"
                called called into))
    | Call { callee = Name (called, slot, _); _ } -> (
      match Option.bind (Ownership_names.variable slot) (callee flow.walk) with
      | Some { result = { is_owned = true; _ }; _ } -> None
      | Some { result = { written = result_written; _ }; _ } ->
        let fix =
          match result_written with
          | Some written -> Printf.sprintf "declare it `): own %s`" written
          | None -> "declare its result `): own T`, with its type"
        in
        placed (fact (Printf.sprintf "`%s`'s result isn't declared new, so %s would share it: %s" called into fix))
      | None ->
        placed
          (fact
             (Printf.sprintf
                "`%s` calls a function this program doesn't declare, so kava can't see its result is new, and %s could share it: declare the function in this program with its result `): own T`, or build a new value here"
                (text ()) into)))
    | New (Name (("Map" | "Set") as made, Global _, _), arguments, _) -> (
      match arguments with
      | [] -> None
      | [ Single (Array_lit (entries, _)) ] ->
        (* Every entry new, as written (the orchestrator's decision of
           12-17, ITEM_LOANS.md): a Map's `[key, value]` by its value, a
           Set's item by its type. *)
        first_found entries (fun (element : Ast.element) ->
            match (made, element, shape) with
            | "Map", Single (Array_lit ([ Single _; Single value ], _)), Some (Map_of (_, value_shape)) -> shared_refusal value (Some value_shape) ~into flow
            | "Map", Single (Array_lit ([ Single _; Single value ], _)), _ -> shared_refusal value None ~into flow
            | "Set", Single item, Some (Set_of item_shape) -> shared_refusal item (Some item_shape) ~into flow
            | _, Single entry, _ -> shared_refusal entry None ~into flow
            | _, Spread (spread, spread_at), _ ->
              Some
                { at = Some spread_at;
                  why = wrong (Printf.sprintf "`...%s` copies entries that can change, so %s would share them: write each entry in place" (Expression_text.spelling spread) into) })
      | _ ->
        placed
          (wrong
             (Printf.sprintf "`new %s(...)` of a value keeps the values it is given, so %s could share them: write its entries in place, or make it empty and add each new value"
                made into)))
    (* A length or a size is a number, whatever it is read from. *)
    | Member { key = "length" | "size"; _ } | Optional_member { key = "length" | "size"; _ } -> None
    | Member _ | Index _ | Optional_member _ | Optional_index _ | Chain _ -> (
      match Ownership_holds.part code flow with Some _ -> None | None -> ( match Ownership_holds.held code flow with Some _ -> None | None -> part_of_plain ()))
    | Number _ | Text _ | Template _ | Boolean _ | Null | Undefined | Unary _ | Binary _ | Instance_of _ | Function _ | Instance _ -> None
    | _ -> unseen ()

(* A name put into a held value: new when it is held (an owned name is
   handed over, the rules about it judge the rest), else refused. *)
and named ?lending code name slot shape ~into flow =
  let at = Ownership_holds.first_place code in
  match Ownership_names.variable slot with
  | None -> Some { at; why = fact (Printf.sprintf "`%s` isn't a variable of this program, so %s could share what it holds: build a new value here" name into) }
  | Some binding -> (
    match tracked flow.path binding with
    | Some held when held.mode <> Plain -> None
    (* Of no known type, `own a` hands the variable over: a later use is
       refused, or poisoned in the checked build (the design's "a store
       into an untyped held value is judged, and checked mode poisons it as
       it poisons a spent name"). *)
    (* It is the value's type that decides: a typed value is held to F8
       wherever it goes. *)
    | _ when shape = None && (not (is_declared_typed flow.walk binding)) && (match at with Some place -> Ownership_names.argument_hold flow.walk place = Owned | None -> false) -> None
    | _ -> (
      let shares = Printf.sprintf "`%s` isn't held, so another name may share it, and %s would share it too" name into in
      let typed = if shape = None then ", or type the place it goes if it holds a string or a number" else "" in
      match loop_item flow.walk binding with
      | Some iterable ->
        Some { at; why = fact (Printf.sprintf "`%s` is an item of `%s`, which isn't held, so %s would share it: build a new value from its fields" name (Expression_text.spelling iterable) into) }
      | None when lending <> None -> (
        (* A loan needs no hand-over: the value is held where it is, and lent. *)
        let word = Option.value lending ~default:"lent" in
        if is_parameter flow.walk binding then
          Some { at; why = fact (Printf.sprintf "%s: take it as `%s %s` in this function too" shares word name) }
        else Some { at; why = fact (Printf.sprintf "%s: hold it (`own const %s = ...`, with a new value) and lend it (`%s %s`)" shares name word name) })
      | None ->
        if is_parameter flow.walk binding then
          Some { at; why = fact (Printf.sprintf "%s: take it as an `own` parameter (`own %s`), or build a new value from its fields%s" shares name typed) }
        else
          Some
            { at;
              why = fact (Printf.sprintf "%s: hold it (`own let %s = ...`, with a new value) and hand it over (`own %s`), or build a new value from its fields%s" shares name name typed) }))

let transfer ?given_back ?lending ~into (code : Ast.expression) (shape : Kava_types.shape option) ~(at : Lexer.source_position) (flow : flow) =
  match shared_refusal ?given_back ?lending code shape ~into flow with
  | Some refused -> Ownership_names.refuse (Option.value refused.at ~default:at) refused.why
  | None -> ()

(* Q8 (Steve, 2026-12-17): a call's `): own T` result is the caller's to
   hold, and a plain name holds nothing, so nothing would free it. [code]
   given to the plain name [name] is noted when it calls a function whose
   result is `own` (Ownership_facts.result_at, through the callee the walk
   knows), with [fix]; Ownership refuses the first noted once the walk has
   refused nothing else, so every other ownership refusal comes first. *)
let rec owned_result_call (code : Ast.expression) (flow : flow) : (string * Ast.expression) option =
  match code with
  | Call { callee = Name (called, slot, _); _ } -> (
    match Option.bind (Ownership_names.variable slot) (callee flow.walk) with
    | Some { result = { is_owned = true; _ }; _ } -> Some (called, code)
    | _ -> None)
  | Array_lit (items, _) -> List.find_map (fun (item : Ast.element) -> match item with Single tree -> owned_result_call tree flow | Spread _ -> None) items
  | Object_lit (parts, _) ->
    List.find_map (fun (part : Ast.object_part) -> match part with Field property -> owned_result_call property.value flow | Object_spread _ -> None) parts
  | Conditional (_, yes, no) | Logical (_, yes, no) -> (
    (* Either arm may give the value, as a derivation follows both. *)
    match owned_result_call yes flow with Some found -> Some found | None -> owned_result_call no flow)
  | Chain inner -> owned_result_call inner flow
  | _ -> None

let plain_bound ~name ~fix (code : Ast.expression) ~(at : Lexer.source_position) (flow : flow) =
  match owned_result_call code flow with
  | Some (called, call) ->
    let why =
      if (match code with Array_lit _ | Object_lit _ -> false | _ -> true) then Printf.sprintf "`%s`'s result is `own`, and the plain name `%s` doesn't hold it, so nothing would free it: hold it, %s" called name fix
      else Printf.sprintf "`%s`'s result is `own`, put in the literal given to the plain name `%s`, which doesn't hold it, so nothing would free it: hold it, %s" called name fix
    in
    plain_bound_noted flow.walk (Option.value (Ownership_holds.first_place call) ~default:at) (fact why)
  | None -> ()

(* The variable a place's receiver starts from: `xs` of `xs[i].parts`. *)
let rec receiver_root (receiver : Ast.expression) : (string * Ast.slot) option =
  match receiver with
  | Name (name, slot, _) -> Some (name, slot)
  | Member { receiver; _ } | Index { receiver; _ } -> receiver_root receiver
  | Chain inner -> receiver_root inner
  | _ -> None

let put_unheld ~(receiver : Ast.expression) (code : Ast.expression) ~(at : Lexer.source_position) (flow : flow) =
  match owned_result_call code flow with
  | Some (called, call) ->
    let place = Expression_text.spelling receiver in
    let fix =
      match receiver_root receiver with
      | Some ("this", _) -> "a class's field can't hold an `own` result: build the value here instead, a literal of its fields"
      | Some (root, slot) -> (
        match Ownership_names.variable slot with
        | Some binding when is_parameter flow.walk binding -> Printf.sprintf "hold it, take it as `inout %s`" root
        | _ -> Printf.sprintf "hold it, declare `%s` with `own` (`own const %s = ...`)" root root)
      | None -> "hold it, put it in a value an `own` name holds"
    in
    plain_bound_noted flow.walk
      (Option.value (Ownership_holds.first_place call) ~default:at)
      (fact (Printf.sprintf "`%s`'s result is `own`, and it is put in `%s`, which no `own` name holds, so nothing would free it: %s" called place fix))
  | None -> ()
