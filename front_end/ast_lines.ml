type printer = { out : Buffer.t; mutable last_node : int }

let header = "kava-tree 1"

let escaped_text (text : string) : string =
  let out = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | '\t' -> Buffer.add_string out "\\t"
      | '\n' -> Buffer.add_string out "\\n"
      | '\\' -> Buffer.add_string out "\\\\"
      | c when Char.code c < 0x20 || Char.code c = 0x7F -> Buffer.add_string out (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char out c)
    text;
  Buffer.contents out

let fault_line ({ why; position = { line; column } } : Lexer.fault) : string =
  String.concat "\t" [ "fault"; string_of_int line; string_of_int column; escaped_text why ] ^ "\n"

let f64_bits (value : float) : string = Printf.sprintf "%016Lx" (Int64.bits_of_float value)

let spelling_text (spelling : Lexer.spelling) : string = match spelling with Integer -> "Integer" | Decimal -> "Decimal"

let add_line printer tag ~parent ~field parts =
  let out = printer.out in
  Buffer.add_string out tag;
  Buffer.add_char out '\t';
  Buffer.add_string out (string_of_int parent);
  Buffer.add_char out '\t';
  Buffer.add_string out field;
  List.iter
    (fun part ->
      Buffer.add_char out '\t';
      Buffer.add_string out part)
    parts;
  Buffer.add_char out '\n'

let print_node printer ~parent ~field kind =
  add_line printer "n" ~parent ~field [ kind ];
  printer.last_node <- printer.last_node + 1;
  printer.last_node

let print_leaf printer ~parent ~field kind = ignore (print_node printer ~parent ~field kind : int)

let print_attribute printer ~parent ~field parts = add_line printer "a" ~parent ~field parts

let print_text printer ~parent ~field text = print_attribute printer ~parent ~field [ escaped_text text ]

let print_texts printer ~parent ~field texts = texts |> List.iter (fun text -> print_text printer ~parent ~field text)

let print_place printer ~parent ~field ({ line; column } : Source_position.t) =
  print_attribute printer ~parent ~field [ string_of_int line; string_of_int column ]

let rec written_text (written : Written_type.t) =
  let held = match written.hold with Some Own_type -> "own " | Some Lent_type -> "lent " | None -> "" in
  let item (inner : Written_type.t) = match inner.hold with Some _ -> "(" ^ written_text inner ^ ")" | None -> written_text inner in
  let fields (each : Written_type.field list) = "{ " ^ String.concat ", " (Long_lists.map (fun (field : Written_type.field) -> field.name ^ ": " ^ written_text field.written) each) ^ " }" in
  held
  ^
  match written.form with
  | Builtin builtin -> Written_type.builtin_spelling builtin
  | Named name -> name
  | Array_of inner -> item inner ^ "[]"
  | Record each -> fields each

let alias_text (body : Written_type.alias_body) =
  match body with
  | Plain written -> written_text written
  | Variants variants ->
    let variant (each : Written_type.variant) =
      let payload = Long_lists.map (fun (field : Written_type.field) -> ", " ^ field.name ^ ": " ^ written_text field.written) each.payload in
      "{ tag: \"" ^ each.tag ^ "\"" ^ String.concat "" payload ^ " }"
    in
    String.concat " | " (Long_lists.map variant variants)

let print_written printer ~parent ~field (written : Written_type.t option) =
  match written with Some typed -> print_text printer ~parent ~field (written_text typed) | None -> ()

let print_numbers printer ~parent ~field numbers =
  numbers |> List.iter (fun number -> print_attribute printer ~parent ~field [ string_of_int number ])

let print_scope printer ~parent ~field (scope : string list option) =
  match scope with
  | Some names ->
    let id = print_node printer ~parent ~field "Scoped" in
    print_texts printer ~parent:id ~field:"1" names
  | None -> print_leaf printer ~parent ~field "Unscoped"

let capture_text captures = if captures then "Captures" else "CapturesNothing"

let slot_parts (slot : Ast.slot) =
  match slot with
  | Unresolved -> invalid_arg "Ast_lines.slot_parts: an unresolved slot, which Resolve never leaves"
  | Local { hops; index } -> [ "Local"; string_of_int hops; string_of_int index ]
  | Global index -> [ "Global"; string_of_int index ]
  | Undeclared -> [ "Undeclared" ]

let print_name printer ~parent ~field ~kind ~name ~slot ~position =
  let id = print_node printer ~parent ~field kind in
  print_text printer ~parent:id ~field:"1" name;
  print_attribute printer ~parent:id ~field:"2" (slot_parts slot);
  print_place printer ~parent:id ~field:"3" position

let binary_text (operator : Operators.binary_operator) =
  match operator with
  | Add -> "Add"
  | Subtract -> "Subtract"
  | Multiply -> "Multiply"
  | Divide -> "Divide"
  | Remainder -> "Remainder"
  | Power -> "Power"
  | Strict_equal -> "StrictEqual"
  | Strict_not_equal -> "StrictNotEqual"
  | Less -> "Less"
  | Less_or_equal -> "LessOrEqual"
  | Greater -> "Greater"
  | Greater_or_equal -> "GreaterOrEqual"
  | Bit_and -> "BitAnd"
  | Bit_or -> "BitOr"
  | Bit_exclusive_or -> "BitExclusiveOr"
  | Shift_left -> "ShiftLeft"
  | Shift_right -> "ShiftRight"
  | Shift_right_unsigned -> "ShiftRightUnsigned"

let logical_text (operator : Operators.logical_operator) = match operator with And -> "And" | Or -> "Or" | Nullish -> "Nullish"

let assignment_parts (operator : Ast.assignment_operator) =
  match operator with
  | Set -> [ "Set" ]
  | Combine combined -> [ "Combine"; binary_text combined ]
  | Logically logical -> [ "Logically"; logical_text logical ]

let unary_text (operator : Operators.unary_operator) =
  match operator with Not -> "Not" | Negate -> "Negate" | Plus -> "Plus" | Type_of -> "TypeOf" | Bit_not -> "BitNot"

let binding_text (binding : Ast.binding) = match binding with Let -> "Let" | Const -> "Const" | Self_name -> "SelfName"

let label_parts (label : int option) = match label with None -> [ "Unlabelled" ] | Some number -> [ "Named"; string_of_int number ]

let rec print_block printer ~parent ~field ({ statements = block_statements; scope = block_scope; captures = block_captures } : Ast.js_block) =
  let id = print_node printer ~parent ~field "Block" in
  print_statements printer ~parent:id ~field:"statements" block_statements;
  print_scope printer ~parent:id ~field:"scoping" (Option.map (fun (declared : Ast.scope) -> declared.names) block_scope);
  print_attribute printer ~parent:id ~field:"capture" [ capture_text block_captures ]

and print_statements printer ~parent ~field statements =
  statements |> List.iter (fun statement -> print_statement printer ~parent ~field statement)

and print_statement printer ~parent ~field (statement : Ast.js_statement) =
  match statement with
  | Expression expression ->
    let id = print_node printer ~parent ~field "Expression" in
    print_expression printer ~parent:id ~field:"1" expression
  | Effect w ->
    let id = print_node printer ~parent ~field "Expression" in
    print_write printer ~parent:id ~field:"1" w
  | Declare (binding, declarators) ->
    let id = print_node printer ~parent ~field "Declare" in
    print_attribute printer ~parent:id ~field:"1" [ binding_text binding ];
    declarators |> List.iter (fun declarator -> print_declarator printer ~parent:id ~field:"2" declarator)
  | Declare_owned owned ->
    let id = print_node printer ~parent ~field "DeclareOwned" in
    print_attribute printer ~parent:id ~field:"1" [ binding_text owned.binding ];
    print_declarator printer ~parent:id ~field:"2" (Ast.owned_declarator owned)
  | Function_declaration { definition; slot; _ } ->
    let id = print_node printer ~parent ~field "FunctionDeclaration" in
    print_function printer ~parent:id ~field:"1" ~name_text:Fun.id definition;
    print_attribute printer ~parent:id ~field:"2" (slot_parts slot)
  | If (test, consequent, alternate) ->
    let id = print_node printer ~parent ~field "If" in
    print_expression printer ~parent:id ~field:"1" test;
    print_statement printer ~parent:id ~field:"2" consequent;
    print_statement printer ~parent:id ~field:"3" alternate
  | While { test = while_test; body = while_body; order = while_order; labels = while_labels } ->
    let id = print_node printer ~parent ~field "While" in
    let id = print_node printer ~parent:id ~field:"1" "WhileLoop" in
    print_expression printer ~parent:id ~field:"test" while_test;
    (match while_order with Test_first clauses -> print_loop_clauses printer ~parent:id clauses | Test_after -> ());
    print_statement printer ~parent:id ~field:"body" while_body;
    let order_text = match while_order with Test_first _ -> "TestFirst" | Test_after -> "TestAfter" in
    print_attribute printer ~parent:id ~field:"order" [ order_text ];
    print_numbers printer ~parent:id ~field:"labels" while_labels
  | For { labels = for_labels; names = for_names; init = for_init; test = for_test; update = for_update; clauses = for_clauses; body = for_body; captures = for_captures } ->
    let id = print_node printer ~parent ~field "For" in
    let id = print_node printer ~parent:id ~field:"1" "ForLoop" in
    print_numbers printer ~parent:id ~field:"labels" for_labels;
    print_texts printer ~parent:id ~field:"names" for_names;
    print_statement printer ~parent:id ~field:"init" for_init;
    (match for_test with
     | Some expression ->
       let id = print_node printer ~parent:id ~field:"test" "Tested" in
       print_expression printer ~parent:id ~field:"1" expression
     | None -> print_leaf printer ~parent:id ~field:"test" "Always");
    (match for_update with
     | Some update ->
       let id = print_node printer ~parent:id ~field:"update" "Updated" in
       (match update with Stepped_by w -> print_write printer ~parent:id ~field:"1" w | Evaluated e -> print_expression printer ~parent:id ~field:"1" e)
     | None -> print_leaf printer ~parent:id ~field:"update" "NoUpdate");
    print_loop_clauses printer ~parent:id for_clauses;
    print_statement printer ~parent:id ~field:"body" for_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_captures ]
  | For_of { labels = for_of_labels; binding = for_of_binding; pattern = for_of_pattern; written = for_of_written; names = for_of_names; iterable = for_of_iterable; clauses = for_of_clauses; body = for_of_body; captures = for_of_captures; position = for_of_position } ->
    let id = print_node printer ~parent ~field "ForOf" in
    let id = print_node printer ~parent:id ~field:"1" "ForOfLoop" in
    print_numbers printer ~parent:id ~field:"labels" for_of_labels;
    print_attribute printer ~parent:id ~field:"binding" [ binding_text for_of_binding ];
    print_pattern printer ~parent:id ~field:"pattern" for_of_pattern;
    print_written printer ~parent:id ~field:"written" for_of_written;
    print_texts printer ~parent:id ~field:"names" for_of_names;
    print_expression printer ~parent:id ~field:"iterable" for_of_iterable;
    print_loop_clauses printer ~parent:id for_of_clauses;
    print_statement printer ~parent:id ~field:"body" for_of_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_of_captures ];
    print_place printer ~parent:id ~field:"at" for_of_position
  | Block_statement inner ->
    let id = print_node printer ~parent ~field "BlockStatement" in
    print_block printer ~parent:id ~field:"1" inner
  | Return expression ->
    let id = print_node printer ~parent ~field "Return" in
    print_expression printer ~parent:id ~field:"1" expression
  | Switch { discriminant = switch_discriminant; cases = switch_cases; scope = switch_scope; captures = switch_captures } ->
    let id = print_node printer ~parent ~field "Switch" in
    let id = print_node printer ~parent:id ~field:"1" "SwitchStatement" in
    print_expression printer ~parent:id ~field:"discriminant" switch_discriminant;
    switch_cases |> List.iter (fun ({ test = case_test; statements = case_statements } : Ast.js_case) ->
        let case_id = print_node printer ~parent:id ~field:"cases" "Case" in
        (match case_test with
         | Some expression ->
           let id = print_node printer ~parent:case_id ~field:"test" "Matches" in
           print_expression printer ~parent:id ~field:"1" expression
         | None -> print_leaf printer ~parent:case_id ~field:"test" "Otherwise");
        print_statements printer ~parent:case_id ~field:"statements" case_statements);
    print_scope printer ~parent:id ~field:"scoping" (Option.map (fun (declared : Ast.scope) -> declared.names) switch_scope);
    print_attribute printer ~parent:id ~field:"capture" [ capture_text switch_captures ]
  | Break label ->
    let id = print_node printer ~parent ~field "Break" in
    print_attribute printer ~parent:id ~field:"1" (label_parts label)
  | Continue label ->
    let id = print_node printer ~parent ~field "Continue" in
    print_attribute printer ~parent:id ~field:"1" (label_parts label)
  | Labelled (number, inner) ->
    let id = print_node printer ~parent ~field "Labelled" in
    print_attribute printer ~parent:id ~field:"1" [ string_of_int number ];
    print_statement printer ~parent:id ~field:"2" inner
  | Empty -> print_leaf printer ~parent ~field "Empty"

and print_pattern printer ~parent ~field (pattern : Ast.js_pattern) =
  match pattern with
  | Leaf target ->
    let id = print_node printer ~parent ~field "Leaf" in
    print_target printer ~parent:id ~field:"1" target
  | Array_pattern (items, rest) ->
    let id = print_node printer ~parent ~field "ArrayPattern" in
    items |> List.iter (fun (item : Ast.js_array_item) ->
        match item with
        | Hole -> print_leaf printer ~parent:id ~field:"1" "Hole"
        | Item { pattern; default } ->
          let item_id = print_node printer ~parent:id ~field:"1" "Item" in
          print_pattern printer ~parent:item_id ~field:"1" pattern;
          print_default printer ~parent:item_id ~field:"2" default);
    print_rest printer ~parent:id ~field:"2" rest
  | Object_pattern (properties, rest) ->
    let id = print_node printer ~parent ~field "ObjectPattern" in
    properties |> List.iter (fun ({ key = property_pattern_key; value = { pattern; default } } : Ast.js_property_pattern) ->
        let property_id = print_node printer ~parent:id ~field:"1" "PropertyPattern" in
        print_text printer ~parent:property_id ~field:"key" property_pattern_key;
        print_pattern printer ~parent:property_id ~field:"pattern" pattern;
        print_default printer ~parent:property_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"2" rest

and print_default printer ~parent ~field (default : Ast.js_value option) =
  match default with
  | Some value ->
    let id = print_node printer ~parent ~field "Defaulted" in
    print_value printer ~parent:id ~field:"1" value
  | None -> print_leaf printer ~parent ~field "NoDefault"

and print_value printer ~parent ~field (value : Ast.js_value) =
  match value with
  | Plain_value expression -> print_expression printer ~parent ~field expression
  | Handed_value expression ->
    let id = print_node printer ~parent ~field "Handed" in
    print_expression printer ~parent:id ~field:"1" expression

and print_expression printer ~parent ~field (expression : Ast.js_expression) = print_spine printer ~parent ~field expression []

and print_spine printer ~parent ~field (expression : Ast.js_expression) (rests : (unit -> unit) list) =
  match expression with
  | Binary { operator; left; right; position; span = _ } ->
    let id = print_node printer ~parent ~field "Binary" in
    print_attribute printer ~parent:id ~field:"1" [ binary_text operator ];
    print_spine printer ~parent:id ~field:"2" left
      ((fun () ->
         print_expression printer ~parent:id ~field:"3" right;
         print_place printer ~parent:id ~field:"4" position)
      :: rests)
  | Logical (operator, left, right) ->
    let id = print_node printer ~parent ~field "Logical" in
    print_attribute printer ~parent:id ~field:"1" [ logical_text operator ];
    print_spine printer ~parent:id ~field:"2" left ((fun () -> print_expression printer ~parent:id ~field:"3" right) :: rests)
  | Member { receiver; key = name; position; span = _ } -> print_member printer ~parent ~field ~kind:"Member" ~receiver ~name ~position rests
  | Index { receiver; key = index; position; span = _ } -> print_index printer ~parent ~field ~kind:"Index" ~receiver ~index ~position rests
  | Call { callee; arguments; position; span = _ } -> print_call printer ~parent ~field ~kind:"Call" ~callee ~arguments ~position rests
  | Optional_member { receiver; key = name; position; span = _ } -> print_member printer ~parent ~field ~kind:"OptionalMember" ~receiver ~name ~position rests
  | Optional_index { receiver; key = index; position; span = _ } -> print_index printer ~parent ~field ~kind:"OptionalIndex" ~receiver ~index ~position rests
  | Optional_call { callee; arguments; position; span = _ } -> print_call printer ~parent ~field ~kind:"OptionalCall" ~callee ~arguments ~position rests
  | Chain inner ->
    let id = print_node printer ~parent ~field "Chain" in
    print_spine printer ~parent:id ~field:"1" inner rests
  | Number _ | Text _ | Template _ | Boolean _ | Null | Undefined | Name _ | Array_lit _ | Object_lit _ | Unary _ | Conditional _ | Written _
  | Function _ ->
    print_form printer ~parent ~field expression;
    List.iter (fun rest -> rest ()) rests

and print_form printer ~parent ~field (expression : Ast.js_expression) =
  match expression with
  | Binary _ | Logical _ | Member _ | Index _ | Call _ | Optional_member _ | Optional_index _ | Optional_call _ | Chain _ ->
    print_spine printer ~parent ~field expression []
  | Number (number, spelling, _) ->
    let id = print_node printer ~parent ~field "Number" in
    print_attribute printer ~parent:id ~field:"1" [ f64_bits number ];
    print_attribute printer ~parent:id ~field:"2" [ spelling_text spelling ]
  | Text text ->
    let id = print_node printer ~parent ~field "Text" in
    print_text printer ~parent:id ~field:"1" text
  | Template (pieces, substitutions, places) ->
    let id = print_node printer ~parent ~field "Template" in
    print_texts printer ~parent:id ~field:"1" pieces;
    print_expressions printer ~parent:id ~field:"2" substitutions;
    places |> List.iter (fun place -> print_place printer ~parent:id ~field:"3" place)
  | Boolean truth ->
    let id = print_node printer ~parent ~field "Boolean" in
    print_attribute printer ~parent:id ~field:"1" [ (if truth then "True" else "False") ]
  | Null -> print_leaf printer ~parent ~field "Null"
  | Undefined -> print_leaf printer ~parent ~field "Undefined"
  | Name (name, slot, position) -> print_name printer ~parent ~field ~kind:"Name" ~name ~slot ~position
  | Array_lit (items, position) ->
    let id = print_node printer ~parent ~field "ArrayLit" in
    print_elements printer ~parent:id ~field:"1" items;
    print_place printer ~parent:id ~field:"2" position
  | Object_lit (parts, _) ->
    let id = print_node printer ~parent ~field "ObjectLit" in
    print_object_parts printer ~parent:id ~field:"1" parts
  | Unary { operator; operand; position; span = _ } ->
    let id = print_node printer ~parent ~field "Unary" in
    print_attribute printer ~parent:id ~field:"1" [ unary_text operator ];
    print_expression printer ~parent:id ~field:"2" operand;
    print_place printer ~parent:id ~field:"3" position
  | Conditional (test, consequent, alternate) ->
    let id = print_node printer ~parent ~field "Conditional" in
    print_expression printer ~parent:id ~field:"1" test;
    print_expression printer ~parent:id ~field:"2" consequent;
    print_expression printer ~parent:id ~field:"3" alternate
  | Written (Nested w) -> print_write printer ~parent ~field w
  | Function definition ->
    let id = print_node printer ~parent ~field "Function" in
    print_function printer ~parent:id ~field:"1" ~name_text:(Option.value ~default:"") definition

and print_call printer ~parent ~field ~kind ~callee ~arguments ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" callee
    ((fun () ->
       print_arguments printer ~parent:id ~field:"2" arguments;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

and print_elements printer ~parent ~field elements =
  elements |> List.iter (fun (element : Ast.js_element) ->
      match element with
      | Single expression ->
        let id = print_node printer ~parent ~field "Single" in
        print_expression printer ~parent:id ~field:"1" expression
      | Spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_arguments printer ~parent ~field arguments =
  arguments |> List.iter (fun (argument : Ast.js_argument) ->
      match argument with
      | Single expression ->
        let id = print_node printer ~parent ~field "Single" in
        print_expression printer ~parent:id ~field:"1" expression
      | Spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position
      | Handed_argument expression ->
        let id = print_node printer ~parent ~field "HandedArgument" in
        print_expression printer ~parent:id ~field:"1" expression
      | Inout_argument expression ->
        let id = print_node printer ~parent ~field "InoutArgument" in
        print_expression printer ~parent:id ~field:"1" expression
      | Lent_argument { place; at } ->
        let id = print_node printer ~parent ~field "LentArgument" in
        print_expression printer ~parent:id ~field:"1" place;
        print_place printer ~parent:id ~field:"2" at)

and print_spread printer ~parent ~field ~expression ~position =
  let id = print_node printer ~parent ~field "Spread" in
  print_expression printer ~parent:id ~field:"1" expression;
  print_place printer ~parent:id ~field:"2" position

and print_write printer ~parent ~field (w : Ast.js_write) =
  match w with
  | Assign { target = written; operator; value = assigned; position; operator_position = _ } ->
    let id = print_node printer ~parent ~field "Assign" in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" (assignment_parts operator);
    print_value printer ~parent:id ~field:"3" assigned;
    print_place printer ~parent:id ~field:"4" position
  | Update { target = written; step; position; operator_position = _ } ->
    let id = print_node printer ~parent ~field "Update" in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" [ (match step with Increment -> "Increment" | Decrement -> "Decrement") ];
    print_place printer ~parent:id ~field:"3" position
  | Destructure (written, assigned, position) ->
    let id = print_node printer ~parent ~field "Destructure" in
    print_pattern printer ~parent:id ~field:"1" written;
    print_value printer ~parent:id ~field:"2" assigned;
    print_place printer ~parent:id ~field:"3" position

and print_cost printer ~parent (cost : Ast.js_claim option) =
  match cost with
  | None -> ()
  | Some { over = Constant; _ } -> print_attribute printer ~parent ~field:"cost" [ "constant" ]
  | Some { over = Over { sized_class; size }; _ } ->
    print_attribute printer ~parent ~field:"cost" [ Ast.sized_class_spelling sized_class ];
    print_expression printer ~parent ~field:"cost_size" size

and print_loop_clauses printer ~parent ({ cost; invariants } : Ast.js_loop_clauses) =
  print_cost printer ~parent cost;
  invariants
  |> List.iter (fun ({ condition; position } : Ast.js_invariant) ->
         print_expression printer ~parent ~field:"invariant" condition;
         print_place printer ~parent ~field:"invariant_at" position)

and print_expressions printer ~parent ~field expressions =
  expressions |> List.iter (fun expression -> print_expression printer ~parent ~field expression)

and print_function : 'name. printer -> parent:int -> field:string -> name_text:('name -> string) -> 'name Ast.js_function_shape -> unit =
 fun printer ~parent ~field ~name_text
    ({ name = function_name; parameters = function_parameters; result = function_result; cost = function_cost; contract = function_contract; locals = function_locals; statements = function_statements; captures = function_captures; position = function_position } :
      _ Ast.js_function_shape) ->
  let id = print_node printer ~parent ~field "FunctionDefinition" in
  print_text printer ~parent:id ~field:"name" (name_text function_name);
  print_texts printer ~parent:id ~field:"parameters" (Ast.parameter_names function_parameters);
  print_parameter_binding printer ~parent:id ~field:"binding" (Ast.parameter_binding function_parameters);
  let parameter_written (parameter : Ast.js_parameter) = match parameter with Named_parameter { written; _ } | Destructured_parameter { written; _ } -> written in
  List.iteri (fun number parameter -> match parameter_written parameter with Some typed -> print_attribute printer ~parent:id ~field:"parameter_type" [ string_of_int number; escaped_text (written_text typed) ] | None -> ()) function_parameters.each;
  (match function_parameters.rest with
   | Some (Named_rest { written; _ } | Destructured_rest { written; _ }) -> print_written printer ~parent:id ~field:"rest_type" written
   | None -> ());
  let parameter_held (parameter : Ast.js_parameter) = match parameter with Named_parameter { hold; _ } -> hold | Destructured_parameter { owned; _ } -> if owned then Some Ast.Own else None in
  List.iteri (fun number parameter -> match parameter_held parameter with Some held -> print_attribute printer ~parent:id ~field:"parameter_hold" [ string_of_int number; Ast.hold_spelling held ] | None -> ()) function_parameters.each;
  (match function_parameters.rest with
   | Some (Named_rest { hold = Some held; _ }) -> print_attribute printer ~parent:id ~field:"rest_hold" [ Ast.hold_spelling held ]
   | Some (Destructured_rest { owned = true; _ }) -> print_attribute printer ~parent:id ~field:"rest_hold" [ Ast.hold_spelling Own ]
   | Some (Named_rest { hold = None; _ } | Destructured_rest { owned = false; _ }) | None -> ());
  (match function_result with
   | Unsaid -> ()
   | Void_said -> print_attribute printer ~parent:id ~field:"result" [ "void" ]
   | Typed_said typed -> print_text printer ~parent:id ~field:"result" (written_text typed));
  print_cost printer ~parent:id function_cost;
  function_contract
  |> List.iter (fun ({ word; condition; position } : Ast.js_contract_clause) ->
         print_expression printer ~parent:id ~field:(Ast.contract_word_spelling word) condition;
         print_place printer ~parent:id ~field:(Ast.contract_word_spelling word ^ "_at") position);
  print_texts printer ~parent:id ~field:"names" function_locals;
  print_statements printer ~parent:id ~field:"statements" function_statements;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text function_captures ];
  print_place printer ~parent:id ~field:"at" function_position

and print_parameter_binding printer ~parent ~field (binding : Ast.js_parameter_binding) =
  match binding with
  | Plain -> print_leaf printer ~parent ~field "Plain"
  | Patterned { items; rest } ->
    let id = print_node printer ~parent ~field "Patterned" in
    items |> List.iter (fun ({ pattern; default } : Ast.js_defaulted_pattern) ->
        let item_id = print_node printer ~parent:id ~field:"items" "Parameter" in
        print_pattern printer ~parent:item_id ~field:"pattern" pattern;
        print_default printer ~parent:item_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"rest" rest

and print_rest printer ~parent ~field (rest : Ast.js_pattern option) =
  match rest with
  | Some inner ->
    let id = print_node printer ~parent ~field "RestOf" in
    print_pattern printer ~parent:id ~field:"1" inner
  | None -> print_leaf printer ~parent ~field "NoRest"

and print_index printer ~parent ~field ~kind ~receiver ~index ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" receiver
    ((fun () ->
       print_expression printer ~parent:id ~field:"2" index;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

and print_member printer ~parent ~field ~kind ~receiver ~name ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" receiver
    ((fun () ->
       print_text printer ~parent:id ~field:"2" name;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

and print_object_parts printer ~parent ~field parts =
  parts |> List.iter (fun (part : Ast.js_object_part) ->
      match part with
      | Field { key = property_key; value = property_value } ->
        let id = print_node printer ~parent ~field "Field" in
        let id = print_node printer ~parent:id ~field:"1" "Property" in
        print_text printer ~parent:id ~field:"key" property_key;
        print_expression printer ~parent:id ~field:"value" property_value
      | Object_spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_target printer ~parent ~field (target : Ast.js_target) =
  match target with
  | To_name (name, slot, position) -> print_name printer ~parent ~field ~kind:"ToName" ~name ~slot ~position
  | To_member (receiver, name) ->
    let id = print_node printer ~parent ~field "ToMember" in
    print_expression printer ~parent:id ~field:"1" receiver;
    print_text printer ~parent:id ~field:"2" name
  | To_index { receiver; key = index; _ } ->
    let id = print_node printer ~parent ~field "ToIndex" in
    print_expression printer ~parent:id ~field:"1" receiver;
    print_expression printer ~parent:id ~field:"2" index

and print_declarator printer ~parent ~field ({ pattern = declarator_pattern; written = declarator_written; init = declarator_init; position = declarator_position } : Ast.js_declarator) =
  let id = print_node printer ~parent ~field "Declarator" in
  print_pattern printer ~parent:id ~field:"pattern" declarator_pattern;
  print_written printer ~parent:id ~field:"written" declarator_written;
  (match declarator_init with
   | Some value ->
     let id = print_node printer ~parent:id ~field:"init" "Initialized" in
     print_value printer ~parent:id ~field:"1" value
   | None -> print_leaf printer ~parent:id ~field:"init" "Uninitialized");
  print_place printer ~parent:id ~field:"at" declarator_position

let program_lines (parsed : (Resolve.js_resolved_program, Lexer.fault) result) =
  match parsed with
  | Ok resolved ->
    let printer = { out = Buffer.create 65536; last_node = 0 } in
    Buffer.add_string printer.out (header ^ "\n");
    let tree = resolved.tree in
    let id = print_node printer ~parent:0 ~field:"program" "Block" in
    List.iter
      (fun (item : Ast.js_item) ->
        match item with
        | Statement statement -> print_statement printer ~parent:id ~field:"statements" statement
        | Expect { condition; position; _ } ->
          let expected = print_node printer ~parent:id ~field:"statements" "Expect" in
          print_expression printer ~parent:expected ~field:"1" condition;
          print_place printer ~parent:expected ~field:"at" position
        | Type_alias { name; body; position } ->
          let alias = print_node printer ~parent:id ~field:"statements" "TypeAlias" in
          print_text printer ~parent:alias ~field:"name" name;
          print_text printer ~parent:alias ~field:"body" (alias_text body);
          print_place printer ~parent:alias ~field:"at" position)
      tree.items;
    print_scope printer ~parent:id ~field:"scoping" (Option.map (fun (declared : Ast.scope) -> declared.names) tree.scope);
    print_attribute printer ~parent:id ~field:"capture" [ capture_text tree.captures ];
    Buffer.contents printer.out
  | Error fault -> header ^ "\n" ^ fault_line fault

let resolved_lines text = program_lines (Front_end.resolved_program text Ast.Core)
