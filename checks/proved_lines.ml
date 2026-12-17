(* Hand-written. The `kava-proved 1` oracle's printer for a program the
   hand middle reads (oracles/roc/ProvedLines.roc's header gives the
   format): whether typing judges it, then what typing proved, its traps in
   met order and its tables sorted by line, column and node word. The one
   place the hand types are bent back into the Roc's text: a site's
   operation prints as the bytecode's node word, a signature with no name
   as "", a result or parameter with no type as `Unknown`. *)

open Middle

let place (position : Lexer.source_position) = Printf.sprintf "%d\t%d" position.line position.column

let integer_text : Kava_integers.integer_type -> string = function I32 -> "i32" | I64 -> "i64"

let step_text : Ast.step -> string = function Increment -> "Increment" | Decrement -> "Decrement"

let fixity_text : Ast.fixity -> string = function Prefix -> "Prefix" | Postfix -> "Postfix"

let compound_text : Trap.compound_operator -> string = function
  | Add_assign -> "+="
  | Subtract_assign -> "-="
  | Multiply_assign -> "*="
  | Remainder_assign -> "%="

(* A trap's kind and its last field, its integer type or `-`. *)
let trap_text (trap : Trap.t) =
  let kind, last =
    match trap.operation with
    | Integer_trap (operation, integer_type) ->
      let kind =
        match operation with
        | Overflow -> "Overflow"
        | Remainder -> "Remainder"
        | Negated -> "Negated"
        | Compound operator -> Reader_lines.tagged "Compound" [ Reader_lines.quoted (compound_text operator) ]
        | Stepped (step, fixity) -> Reader_lines.tagged "Stepped" [ step_text step; fixity_text fixity ]
        | Divided -> "Divided"
        | Floored -> "Floored"
        | Converted -> Reader_lines.tagged "Converted" [ integer_text integer_type ]
        | Wrapped -> "Wrapped"
        | Absolute -> "Absolute"
        | Powered -> "Powered"
      in
      (kind, integer_text integer_type)
    | Kept (Kept_integer integer_type) -> ("Kept", integer_text integer_type)
    | Kept Kept_number -> ("Kept", "number")
    | Item_trap Indexed -> ("Indexed", "-")
    | Item_trap Stored -> ("Stored", "-")
    | Item_trap Missing -> ("Missing", "-")
    | Made_length -> ("Made_length", "-")
  in
  place trap.position ^ "\t" ^ kind ^ "\t" ^ last

let node_word : Typing_facts.operation -> string = function
  | Binary_operation -> "Binary"
  | Unary_operation -> "Unary"
  | Step -> "Step"
  | Call -> "Call"
  | Member_read -> "Member"
  | Index_read -> "Index"
  | Array_literal -> "ArrayLit"
  | Rest_copy -> "Rest"

let proof_text = function Some shape -> Reader_lines.tagged "Proved" [ Reader_lines.shape_text shape ] | None -> "Unknown"

let signature_text (signature : Typing_facts.signature) =
  let parameters =
    Long_lists.map (fun (parameter : Typing_facts.parameter) -> "(" ^ Reader_lines.quoted parameter.name ^ ", " ^ proof_text parameter.shape ^ ")") signature.parameters
  in
  place signature.position ^ "\t" ^ Reader_lines.name_text signature.name ^ "\t" ^ proof_text (Typing_facts.result_shape signature.result) ^ "\t" ^ Reader_lines.listed parameters

let by_place (one : Lexer.source_position) (other : Lexer.source_position) = compare (one.line, one.column) (other.line, other.column)

(* A section: its heading and count, then each item numbered. *)
let section out heading item items =
  Printf.bprintf out "%s\t%d\n" heading (List.length items);
  List.iteri (fun index text -> Printf.bprintf out "%s\t%d\t%s\n" item index text) items

let lines ~is_judged ~(declared_fields : Lexer.source_position list) (proved : Typing.proved) =
  let facts = proved.typing in
  let out = Buffer.create 1024 in
  Printf.bprintf out "judged\t%s\n" (Reader_lines.bool_text is_judged);
  section out "traps" "trap" (Long_lists.map trap_text proved.traps);
  (* Every declared field, as the oracle lists them: the reader's, since
     typing keeps only the first, its one reader's (D7). *)
  (match (declared_fields, facts.first_declared_field) with
   | first :: _, Some kept when first.offset <> kept.offset -> invalid_arg "proved_lines: typing's first declared field is not the reader's"
   | _ -> ());
  section out "declared-fields" "declared-field" (Long_lists.map place declared_fields);
  let bindings = List.stable_sort (fun (one, _) (other, _) -> by_place one other) (Typing_facts.Position_map.bindings facts.binding_shapes) in
  section out "bindings" "binding" (Long_lists.map (fun (position, shape) -> place position ^ "\t" ^ Reader_lines.shape_text shape) bindings);
  let expressions =
    List.stable_sort
      (fun ((one : Typing_facts.site), _) ((other : Typing_facts.site), _) ->
        match by_place one.position other.position with 0 -> String.compare (node_word one.operation) (node_word other.operation) | order -> order)
      (Typing_facts.Site_map.bindings facts.operation_shapes)
  in
  section out "expressions" "expression"
    (Long_lists.map (fun ((site : Typing_facts.site), shape) -> place site.position ^ "\t" ^ node_word site.operation ^ "\t" ^ Reader_lines.shape_text shape) expressions);
  let signatures =
    List.stable_sort
      (fun (one : Typing_facts.signature) (other : Typing_facts.signature) -> by_place one.position other.position)
      (Long_lists.map snd (Typing_facts.Function_map.bindings facts.signatures))
  in
  section out "signatures" "signature" (Long_lists.map signature_text signatures);
  Buffer.contents out
