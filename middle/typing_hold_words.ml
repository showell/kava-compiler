(* C: no ownership words on numbers (docs/ITEM_LOANS.md, part C):
   typing_hold_words.mli says what it judges. *)

module State = Typing_state

(* What a copied value is called in a message: a union, or a scalar. *)
let copied (shape : Kava_types.shape option) = match shape with Some (Union _) -> "a union" | _ -> "a scalar"

let wrong at why : Refusal.t = { rule = Typing; why = Refusal_kinds.said Wrong why; position = at }

let spelled (shape : Kava_types.shape option) = match shape with Some known -> Kava_types.spelling known | None -> "?"

(* A variable's type as typing proved it, if it did. *)
let variable_shape (state : State.t) binding : Kava_types.shape option =
  match Hashtbl.find_opt state.bindings binding with
  | Some (Typed shape) | Some (Local (Declared shape)) | Some (Local (Plain shape)) -> Some shape
  | _ -> None

let hold_word (hold : Kava_types.hold) = match hold with Owned -> "own" | Lent -> "lent" | In_out -> "inout" | Shared -> ""

type written_function = { name : string option; names : Ast.parameter_name list }

let refusal (reader : Reader_facts.t) (resolved : Resolve.resolved_program) (state : State.t) : Refusal.t option =
  let found = ref [] in
  let add (refused : Refusal.t) = found := refused :: !found in
  let functions = Hashtbl.create 32 in
  let calls = ref [] in
  let initializers = Hashtbl.create 32 in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Function definition) ->
        Hashtbl.replace functions definition.position.offset { name = definition.name; names = definition.parameters.names }
      | A_statement (Function_declaration { definition; _ }) ->
        Hashtbl.replace functions definition.position.offset { name = Some definition.name; names = definition.parameters.names }
      | An_expression (Call { callee; arguments; _ }) -> calls := (callee, arguments) :: !calls
      | A_statement (Declare (_, declarators)) ->
        List.iter
          (fun (declarator : Ast.declarator) ->
            match (declarator.pattern, declarator.init) with
            | Leaf (To_name (_, _, at)), Some init -> Hashtbl.replace initializers at.offset init
            | _ -> ())
          declarators
      | _ -> ())
    resolved.tree.statements;
  let signatures = Hashtbl.create 32 in
  List.iter (fun (signed : Reader_facts.signature) -> Hashtbl.replace signatures signed.function_offset signed) reader.signatures;
  (* D1, D3 and D5 on a parameter. *)
  List.iter
    (fun (held : Reader_facts.parameter_holds) ->
      match Hashtbl.find_opt functions held.function_offset with
      | None -> ()
      | Some written ->
        let names = List.filter (fun (named : Ast.parameter_name) -> named.position.origin = Written) written.names in
        let shapes =
          match Hashtbl.find_opt signatures held.function_offset with
          | Some signed ->
            Long_lists.map (fun (parameter : Reader_facts.signed_parameter) -> match parameter.shape with Typed typed -> Some typed.shape | Untyped -> None) signed.parameters
          | None -> []
        in
        List.iteri
          (fun number (each : Reader_facts.parameter_hold) ->
            let shape = Option.join (List.nth_opt shapes number) in
            match (each.hold, List.nth_opt names number) with
            | In_out, Some named when Ownership_facts.is_unchanging shape ->
              let function_name = Option.value written.name ~default:"f" in
              add
                (wrong named.position
                   (if shape = Some Text then
                      (* A string's wording, which Steve saw (12-17). *)
                      Printf.sprintf
                        "a string can't be changed in place, and a new value wouldn't reach the caller: drop `inout` and return the new string: `%s(%s: string): string`"
                        function_name named.name
                    else
                      Printf.sprintf "`inout` on `%s`, %s, can't reach the caller, since a call can't change %s: drop `inout` and return the new value, `%s(%s): %s`"
                        named.name (Typing_shapes.articled_name (Option.get shape)) (copied shape) function_name (named.name ^ ": " ^ spelled shape) (spelled shape)))
            | ((Owned | Lent) as hold), Some named when Ownership_facts.is_scalar shape ->
              add
                (wrong named.position
                   (Printf.sprintf "`%s` on `%s`, %s, does nothing, since %s is copied: drop it, `%s`" (hold_word hold) named.name
                      (Typing_shapes.articled_name (Option.get shape)) (copied shape) (named.name ^ ": " ^ spelled shape)))
            | _ -> ())
          held.holds)
    reader.parameter_holds;
  (* D5 on an owned declaration, its type declared or proved. *)
  let declared_at = Hashtbl.create 32 in
  List.iter (fun ((at : Lexer.source_position), binding) -> Hashtbl.replace declared_at at.offset (at, binding)) state.declared;
  let typed_names = Hashtbl.create 32 in
  List.iter (fun (typed : Reader_facts.typed_name) -> Hashtbl.replace typed_names typed.name_offset typed.shape) reader.typed_names;
  List.iter
    (fun (owned : Reader_facts.owned_declaration) ->
      match Hashtbl.find_opt declared_at owned.name_offset with
      | Some (at, binding) ->
        (* A literal with a fraction is a number already; a bare integer
           literal has no type yet (it may be an i32, an i64 or a number). *)
        let literal_shape : Kava_types.shape option =
          match Hashtbl.find_opt initializers owned.name_offset with
          | Some (Number (value, _, _)) when not (Float.is_integer value) -> Some Number
          | _ -> None
        in
        let shape =
          match (Hashtbl.find_opt typed_names owned.name_offset, variable_shape state binding) with
          | Some shape, _ | None, Some shape -> Some shape
          | None, None -> literal_shape
        in
        let name = match Option.map (fun index -> (Tokens.get reader.tokens index).kind) (Tokens.index_at_offset reader.tokens at.offset) with Some (Name word) -> word | _ -> "x" in
        if Ownership_facts.is_scalar shape then
          add
            (wrong at
               (Printf.sprintf "`own` on `%s`, %s, does nothing, since %s is copied: drop it, `%s %s`" name
                  (Typing_shapes.articled_name (Option.get shape)) (copied shape) (if owned.is_fixed then "const" else "let") name))
      | None -> ())
    reader.owned_declared;
  (* An argument's type as typing proved it: a name's, or the read's or the
     call's the walk kept (Typing_facts' operations by C1's sites). *)
  let operation operation (position : Lexer.source_position) =
    Typing_facts.Site_map.find_opt { operation; position } state.facts.operation_shapes
  in
  let rec expression_shape (tree : Ast.expression) : Kava_types.shape option =
    match tree with
    | Name (_, Local { binding; _ }, _) -> variable_shape state binding
    | Name _ -> None
    | Member { receiver; key; position; _ } -> (
      match operation Member_read position with
      | Some shape -> Some shape
      | None -> ( match expression_shape receiver with Some (Record fields) -> List.assoc_opt key fields | _ -> None))
    | Index { receiver; position; _ } -> (
      match operation Index_read position with
      | Some shape -> Some shape
      | None -> ( match expression_shape receiver with Some (Array_of item) -> Some item | Some Text -> Some Text | _ -> None))
    | Call { position; _ } -> operation Call position
    | Chain inner -> expression_shape inner
    | _ -> None
  in
  (* D5 on a result: `): own T` of a scalar type. *)
  List.iter
    (fun offset ->
      match Hashtbl.find_opt signatures offset with
      | Some { Reader_facts.result = Typed_result typed; _ } when Ownership_facts.is_scalar (Some typed.shape) -> (
        match Tokens.index_at_offset reader.tokens offset with
        | Some index ->
          let at = (Tokens.get reader.tokens index).position in
          add
            (wrong at
               (Printf.sprintf "`own` on a result of %s does nothing, since %s is copied: drop it, `): %s`"
                  (Typing_shapes.articled_name typed.shape) (copied (Some typed.shape)) (Kava_types.spelling typed.shape)))
        | None -> ())
      | _ -> ())
    reader.owned_results;
  (* D2, D2s, D4 and D4c at a call. *)
  let holds = Hashtbl.create 32 in
  List.iter (fun (held : Reader_facts.argument_hold) -> Hashtbl.replace holds held.argument_offset held.hold) reader.argument_holds;
  let constants = Hashtbl.create 32 in
  List.iter (fun index -> Hashtbl.replace constants (Tokens.start_offset reader.tokens index) ()) reader.constants;
  List.iter
    (fun (callee, arguments) ->
      let callee_text () = Expression_text.spelling callee in
      List.iter
        (fun (argument : Ast.element) ->
          match argument with
          | Spread _ -> ()
          | Single tree -> (
            match Ownership_holds.first_place tree with
            | None -> ()
            | Some at -> (
              let hold = Option.value (Hashtbl.find_opt holds at.offset) ~default:Kava_types.Shared in
              let text () = Expression_text.spelling tree in
              let variable (slot : Ast.slot) = match slot with Local { binding; _ } -> Some binding | _ -> None in
              let shape = expression_shape tree in
              let is_item : bool = match tree with Index _ -> true | _ -> false in
              let call_with written = Printf.sprintf "`%s(%s)`" (callee_text ()) written in
              match (hold, shape) with
              | Lent, Some Text when is_item ->
                add (wrong at (Printf.sprintf "`lent %s` lends a string item, which is copied and isn't owned: drop it, %s" (text ()) (call_with (text ()))))
              | (Lent | Owned), _ when Ownership_facts.is_scalar shape ->
                add (wrong at (Printf.sprintf "`%s %s` on %s does nothing, since %s is copied: drop it, %s" (hold_word hold) (text ()) (Typing_shapes.articled_name (Option.get shape)) (copied shape) (call_with (text ()))))
              | In_out, _ when Ownership_facts.is_unchanging shape -> (
                let is_const : bool =
                  match tree with
                  | Name (_, slot, _) -> (
                    match Option.bind (variable slot) (Hashtbl.find_opt state.declared_places) with
                    | Some (place : Lexer.source_position) -> Hashtbl.mem constants place.offset
                    | None -> false)
                  | _ -> false
                in
                let both_ends = Printf.sprintf "drop `inout` here and on `%s`'s parameter" (callee_text ()) in
                if is_const then
                  add (wrong at (Printf.sprintf "`inout %s` lends a `const` %s for change, and nothing can change it: %s" (text ()) (spelled shape) both_ends))
                else
                  add
                    (wrong at
                       (let text = text () in
                        Printf.sprintf "`inout %s` lends %s for change, which a call can't change: %s, return the new value, and write `%s = %s`" text
                          (Typing_shapes.articled_name (Option.get shape)) both_ends text (Printf.sprintf "%s(%s)" (callee_text ()) text))))
              | _ -> ())))
        arguments)
    !calls;
  List.fold_left
    (fun first (refused : Refusal.t) -> match first with Some (best : Refusal.t) when best.position.offset <= refused.position.offset -> first | _ -> Some refused)
    None !found
