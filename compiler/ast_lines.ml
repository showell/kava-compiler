(* Cut over from the transpiler's output for js/roc/AstLines.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* The tree printer: a program's tree, or the parser's fault, as the lines
   of the `kava-tree 1` format the tree oracles hold (AstLines.roc's header
   says the format). A node's line is `n <parent> <field> <kind>` and makes
   the next node; an attribute's is `a <parent> <field> <parts...>`; fields
   are tab-separated, and `parent` is the parent node's number (0 for the
   root).

   Every printer writes into one Buffer and counts the nodes as it goes:
   `printer.last_node` is the last node's number, so a printer reads it right
   after printing a node to number that node's children. *)


(* The lines printed so far, and the last node's number. *)
type printer = { out : Buffer.t; mutable last_node : int }

let header = "kava-tree 1"

(* The helpers below came from TokenLines (kava-tokens 1), the token
   oracle's printer, which retired with its oracle (docs/GATES.md); the
   tree's texts, numbers and fault line keep its format. *)

(* A text as the oracle prints it: a tab, a newline and a backslash as
   `\t`, `\n` and `\\`, any other control byte as `\xhh`, every other byte
   as it is. *)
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

(* An F64's 64 bits as 16 lowercase hex digits, as Roc's F64.to_bits
   prints them. *)
let f64_bits (value : float) : string = Printf.sprintf "%016Lx" (Int64.bits_of_float value)

let spelling_text (spelling : Lexer.spelling) : string = match spelling with Integer -> "Integer" | Decimal -> "Decimal"


(* One line: its tag (`n` or `a`), its parent node, as which field, then
   its parts, tab-separated. *)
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

(* A node's line: the next node, of kind [kind]. *)
let print_node printer ~parent ~field kind =
  add_line printer "n" ~parent ~field [ kind ];
  printer.last_node <- printer.last_node + 1

(* An attribute's line: of node [parent], its value's parts. *)
let print_attribute printer ~parent ~field parts = add_line printer "a" ~parent ~field parts

let print_text printer ~parent ~field text = print_attribute printer ~parent ~field [ escaped_text text ]

let print_texts printer ~parent ~field texts = texts |> List.iter (fun text -> print_text printer ~parent ~field text)

let print_place printer ~parent ~field ({ line; column } : Lexer.source_position) =
  print_attribute printer ~parent ~field [ string_of_int line; string_of_int column ]

let print_numbers printer ~parent ~field numbers =
  numbers |> List.iter (fun number -> print_attribute printer ~parent ~field [ string_of_int number ])

let print_scoping printer ~parent ~field (scoping : Ast.scoping) =
  match scoping with
  | Scoped names ->
    print_node printer ~parent ~field "Scoped";
    print_texts printer ~parent:printer.last_node ~field:"1" names
  | Unscoped -> print_node printer ~parent ~field "Unscoped"

(* Whether a scope's names are captured by a function inside it, as the
   format spells it. *)
let capture_text captures = if captures then "Captures" else "CapturesNothing"

let slot_parts (slot : Ast.slot) =
  match slot with
  | Unresolved -> invalid_arg "Ast_lines.slot_parts: an unresolved slot, which Resolve never leaves"
  | Local { hops; index } -> [ "Local"; string_of_int hops; string_of_int index ]
  | Global index -> [ "Global"; string_of_int index ]
  | Undeclared -> [ "Undeclared" ]

(* A name, read (`Name`) or written (`ToName`): its text, slot and place. *)
let print_name printer ~parent ~field ~kind ~name ~slot ~position =
  print_node printer ~parent ~field kind;
  let id = printer.last_node in
  print_text printer ~parent:id ~field:"1" name;
  print_attribute printer ~parent:id ~field:"2" (slot_parts slot);
  print_place printer ~parent:id ~field:"3" position

let binary_text (operator : Ast.binary_operator) =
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

let logical_text (operator : Ast.logical_operator) = match operator with And -> "And" | Or -> "Or" | Nullish -> "Nullish"

let assignment_parts (operator : Ast.assignment_operator) =
  match operator with
  | Set -> [ "Set" ]
  | Combine combined -> [ "Combine"; binary_text combined ]
  | Logically logical -> [ "Logically"; logical_text logical ]

let unary_text (operator : Ast.unary_operator) =
  match operator with Not -> "Not" | Negate -> "Negate" | Plus -> "Plus" | Type_of -> "TypeOf" | Bit_not -> "BitNot"

let binding_text (binding : Ast.binding) = match binding with Let -> "Let" | Const -> "Const" | Self_name -> "SelfName"

let label_parts (label : int option) = match label with None -> [ "Unlabelled" ] | Some number -> [ "Named"; string_of_int number ]

let rec print_block printer ~parent ~field ({ statements = block_statements; scoping = block_scoping; captures = block_captures } : Ast.block) =
  print_node printer ~parent ~field "Block";
  let id = printer.last_node in
  print_statements printer ~parent:id ~field:"statements" block_statements;
  print_scoping printer ~parent:id ~field:"scoping" block_scoping;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text block_captures ]

and print_statements printer ~parent ~field statements =
  statements |> List.iter (fun statement -> print_statement printer ~parent ~field statement)

(* A workhorse: one case a statement kind, each the node and its children in
   the format's order. *)
and print_statement printer ~parent ~field (statement : Ast.statement) =
  match statement with
  | Expression expression ->
    print_node printer ~parent ~field "Expression";
    print_expression printer ~parent:printer.last_node ~field:"1" expression
  | Declare (binding, declarators) ->
    print_node printer ~parent ~field "Declare";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ binding_text binding ];
    declarators |> List.iter (fun declarator -> print_declarator printer ~parent:id ~field:"2" declarator)
  | Function_declaration (definition, slot) ->
    print_node printer ~parent ~field "FunctionDeclaration";
    let id = printer.last_node in
    print_function printer ~parent:id ~field:"1" definition;
    print_attribute printer ~parent:id ~field:"2" (slot_parts slot)
  | If (test, consequent, alternate) ->
    print_node printer ~parent ~field "If";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" test;
    print_statement printer ~parent:id ~field:"2" consequent;
    print_statement printer ~parent:id ~field:"3" alternate
  | While { test = while_test; body = while_body; order = while_order; labels = while_labels } ->
    print_node printer ~parent ~field "While";
    print_node printer ~parent:printer.last_node ~field:"1" "WhileLoop";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"test" while_test;
    print_statement printer ~parent:id ~field:"body" while_body;
    let order_text = match while_order with Test_first -> "TestFirst" | Test_after -> "TestAfter" in
    print_attribute printer ~parent:id ~field:"order" [ order_text ];
    print_numbers printer ~parent:id ~field:"labels" while_labels
  | For { labels = for_labels; names = for_names; init = for_init; test = for_test; update = for_update; body = for_body; captures = for_captures } ->
    print_node printer ~parent ~field "For";
    print_node printer ~parent:printer.last_node ~field:"1" "ForLoop";
    let id = printer.last_node in
    print_numbers printer ~parent:id ~field:"labels" for_labels;
    print_texts printer ~parent:id ~field:"names" for_names;
    print_statement printer ~parent:id ~field:"init" for_init;
    (match for_test with
     | Tested expression ->
       print_node printer ~parent:id ~field:"test" "Tested";
       print_expression printer ~parent:printer.last_node ~field:"1" expression
     | Always -> print_node printer ~parent:id ~field:"test" "Always");
    (match for_update with
     | Some expression ->
       print_node printer ~parent:id ~field:"update" "Updated";
       print_expression printer ~parent:printer.last_node ~field:"1" expression
     | None -> print_node printer ~parent:id ~field:"update" "NoUpdate");
    print_statement printer ~parent:id ~field:"body" for_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_captures ]
  | For_of { labels = for_of_labels; binding = for_of_binding; pattern = for_of_pattern; names = for_of_names; iterable = for_of_iterable; body = for_of_body; captures = for_of_captures; position = for_of_position } ->
    print_node printer ~parent ~field "ForOf";
    print_node printer ~parent:printer.last_node ~field:"1" "ForOfLoop";
    let id = printer.last_node in
    print_numbers printer ~parent:id ~field:"labels" for_of_labels;
    print_attribute printer ~parent:id ~field:"binding" [ binding_text for_of_binding ];
    print_pattern printer ~parent:id ~field:"pattern" for_of_pattern;
    print_texts printer ~parent:id ~field:"names" for_of_names;
    print_expression printer ~parent:id ~field:"iterable" for_of_iterable;
    print_statement printer ~parent:id ~field:"body" for_of_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_of_captures ];
    print_place printer ~parent:id ~field:"at" for_of_position
  | Block_statement inner ->
    print_node printer ~parent ~field "BlockStatement";
    print_block printer ~parent:printer.last_node ~field:"1" inner
  | Return expression ->
    print_node printer ~parent ~field "Return";
    print_expression printer ~parent:printer.last_node ~field:"1" expression
  | Throw (expression, position) ->
    print_node printer ~parent ~field "Throw";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" expression;
    print_place printer ~parent:id ~field:"2" position
  | Try { block; handler; finalizer } ->
    print_node printer ~parent ~field "Try";
    print_node printer ~parent:printer.last_node ~field:"1" "TryStatement";
    let id = printer.last_node in
    print_block printer ~parent:id ~field:"block" block;
    (match handler with
     | Some clause ->
       print_node printer ~parent:id ~field:"handler" "Caught";
       print_catch_clause printer ~parent:printer.last_node ~field:"1" clause
     | None -> print_node printer ~parent:id ~field:"handler" "Uncaught");
    (match finalizer with
     | Some finally_block ->
       print_node printer ~parent:id ~field:"finalizer" "Finally";
       print_block printer ~parent:printer.last_node ~field:"1" finally_block
     | None -> print_node printer ~parent:id ~field:"finalizer" "NoFinally")
  | Switch { discriminant = switch_discriminant; cases = switch_cases; scoping = switch_scoping; captures = switch_captures } ->
    print_node printer ~parent ~field "Switch";
    print_node printer ~parent:printer.last_node ~field:"1" "SwitchStatement";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"discriminant" switch_discriminant;
    switch_cases |> List.iter (fun ({ test = case_test; statements = case_statements } : Ast.case) ->
        print_node printer ~parent:id ~field:"cases" "Case";
        let case_id = printer.last_node in
        (match case_test with
         | Matches expression ->
           print_node printer ~parent:case_id ~field:"test" "Matches";
           print_expression printer ~parent:printer.last_node ~field:"1" expression
         | Otherwise -> print_node printer ~parent:case_id ~field:"test" "Otherwise");
        print_statements printer ~parent:case_id ~field:"statements" case_statements);
    print_scoping printer ~parent:id ~field:"scoping" switch_scoping;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text switch_captures ]
  | Break label ->
    print_node printer ~parent ~field "Break";
    print_attribute printer ~parent:printer.last_node ~field:"1" (label_parts label)
  | Continue label ->
    print_node printer ~parent ~field "Continue";
    print_attribute printer ~parent:printer.last_node ~field:"1" (label_parts label)
  | Labelled (number, inner) ->
    print_node printer ~parent ~field "Labelled";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ string_of_int number ];
    print_statement printer ~parent:id ~field:"2" inner
  | Empty -> print_node printer ~parent ~field "Empty"

and print_catch_clause printer ~parent ~field ({ parameter = catch_parameter; names = catch_names; body = catch_body; captures = catch_captures; position = catch_position } : Ast.catch_clause) =
  print_node printer ~parent ~field "CatchClause";
  let id = printer.last_node in
  (match catch_parameter with
   | Some bound ->
     print_node printer ~parent:id ~field:"parameter" "Bound";
     print_pattern printer ~parent:printer.last_node ~field:"1" bound
   | None -> print_node printer ~parent:id ~field:"parameter" "Unbound");
  print_texts printer ~parent:id ~field:"names" catch_names;
  print_block printer ~parent:id ~field:"body" catch_body;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text catch_captures ];
  print_place printer ~parent:id ~field:"at" catch_position

and print_pattern printer ~parent ~field (pattern : Ast.pattern) =
  match pattern with
  | Leaf target ->
    print_node printer ~parent ~field "Leaf";
    print_target printer ~parent:printer.last_node ~field:"1" target
  | Array_pattern (items, rest) ->
    print_node printer ~parent ~field "ArrayPattern";
    let id = printer.last_node in
    items |> List.iter (fun (item : Ast.array_item) ->
        match item with
        | Hole -> print_node printer ~parent:id ~field:"1" "Hole"
        | Item { pattern; default } ->
          print_node printer ~parent:id ~field:"1" "Item";
          let item_id = printer.last_node in
          print_pattern printer ~parent:item_id ~field:"1" pattern;
          print_default printer ~parent:item_id ~field:"2" default);
    print_rest printer ~parent:id ~field:"2" rest
  | Object_pattern (properties, rest) ->
    print_node printer ~parent ~field "ObjectPattern";
    let id = printer.last_node in
    properties |> List.iter (fun ({ key = property_pattern_key; value = { pattern; default } } : Ast.property_pattern) ->
        print_node printer ~parent:id ~field:"1" "PropertyPattern";
        let property_id = printer.last_node in
        print_text printer ~parent:property_id ~field:"key" property_pattern_key;
        print_pattern printer ~parent:property_id ~field:"pattern" pattern;
        print_default printer ~parent:property_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"2" rest

and print_default printer ~parent ~field (default : Ast.expression option) =
  match default with
  | Some expression ->
    print_node printer ~parent ~field "Defaulted";
    print_expression printer ~parent:printer.last_node ~field:"1" expression
  | None -> print_node printer ~parent ~field "NoDefault"

(* A workhorse: one case an expression kind, as print_statement. *)
and print_expression printer ~parent ~field (expression : Ast.expression) =
  match expression with
  | Number (number, spelling) ->
    print_node printer ~parent ~field "Number";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ f64_bits number ];
    print_attribute printer ~parent:id ~field:"2" [ spelling_text spelling ]
  | Text text ->
    print_node printer ~parent ~field "Text";
    print_text printer ~parent:printer.last_node ~field:"1" text
  | Template (pieces, substitutions, places) ->
    print_node printer ~parent ~field "Template";
    let id = printer.last_node in
    print_texts printer ~parent:id ~field:"1" pieces;
    print_expressions printer ~parent:id ~field:"2" substitutions;
    places |> List.iter (fun place -> print_place printer ~parent:id ~field:"3" place)
  | Boolean truth ->
    print_node printer ~parent ~field "Boolean";
    print_attribute printer ~parent:printer.last_node ~field:"1" [ (if truth then "True" else "False") ]
  | Null -> print_node printer ~parent ~field "Null"
  | Undefined -> print_node printer ~parent ~field "Undefined"
  | Name (name, slot, position) -> print_name printer ~parent ~field ~kind:"Name" ~name ~slot ~position
  | Array_lit (items, position) ->
    print_node printer ~parent ~field "ArrayLit";
    let id = printer.last_node in
    print_elements printer ~parent:id ~field:"1" items;
    print_place printer ~parent:id ~field:"2" position
  | Object_lit parts ->
    print_node printer ~parent ~field "ObjectLit";
    print_object_parts printer ~parent:printer.last_node ~field:"1" parts
  | Unary (operator, operand, position) ->
    print_node printer ~parent ~field "Unary";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ unary_text operator ];
    print_expression printer ~parent:id ~field:"2" operand;
    print_place printer ~parent:id ~field:"3" position
  | Binary (operator, left, right, position) ->
    print_node printer ~parent ~field "Binary";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ binary_text operator ];
    print_expression printer ~parent:id ~field:"2" left;
    print_expression printer ~parent:id ~field:"3" right;
    print_place printer ~parent:id ~field:"4" position
  | Logical (operator, left, right) ->
    print_node printer ~parent ~field "Logical";
    let id = printer.last_node in
    print_attribute printer ~parent:id ~field:"1" [ logical_text operator ];
    print_expression printer ~parent:id ~field:"2" left;
    print_expression printer ~parent:id ~field:"3" right
  | Conditional (test, consequent, alternate) ->
    print_node printer ~parent ~field "Conditional";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" test;
    print_expression printer ~parent:id ~field:"2" consequent;
    print_expression printer ~parent:id ~field:"3" alternate
  | Assign (written, operator, assigned, position) ->
    print_node printer ~parent ~field "Assign";
    let id = printer.last_node in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" (assignment_parts operator);
    print_expression printer ~parent:id ~field:"3" assigned;
    print_place printer ~parent:id ~field:"4" position
  | Update (written, step, fixity, position) ->
    print_node printer ~parent ~field "Update";
    let id = printer.last_node in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" [ (match step with Increment -> "Increment" | Decrement -> "Decrement") ];
    print_attribute printer ~parent:id ~field:"3" [ (match fixity with Prefix -> "Prefix" | Postfix -> "Postfix") ];
    print_place printer ~parent:id ~field:"4" position
  | Member (receiver, name, position) -> print_member printer ~parent ~field ~kind:"Member" ~receiver ~name ~position
  | Index (receiver, index, position) -> print_index printer ~parent ~field ~kind:"Index" ~receiver ~index ~position
  | Call (callee, arguments, position) -> print_call printer ~parent ~field ~kind:"Call" ~callee ~arguments ~position
  | Optional_member (receiver, name, position) -> print_member printer ~parent ~field ~kind:"OptionalMember" ~receiver ~name ~position
  | Optional_index (receiver, index, position) -> print_index printer ~parent ~field ~kind:"OptionalIndex" ~receiver ~index ~position
  | Optional_call (callee, arguments, position) -> print_call printer ~parent ~field ~kind:"OptionalCall" ~callee ~arguments ~position
  | Chain inner ->
    print_node printer ~parent ~field "Chain";
    print_expression printer ~parent:printer.last_node ~field:"1" inner
  | Function definition ->
    print_node printer ~parent ~field "Function";
    print_function printer ~parent:printer.last_node ~field:"1" definition
  | Destructure (written, assigned, position) ->
    print_node printer ~parent ~field "Destructure";
    let id = printer.last_node in
    print_pattern printer ~parent:id ~field:"1" written;
    print_expression printer ~parent:id ~field:"2" assigned;
    print_place printer ~parent:id ~field:"3" position
  | New (callee, arguments, position) -> print_call printer ~parent ~field ~kind:"New" ~callee ~arguments ~position
  | Instance (classes, methods) ->
    print_node printer ~parent ~field "Instance";
    let id = printer.last_node in
    print_texts printer ~parent:id ~field:"1" classes;
    print_expression printer ~parent:id ~field:"2" methods
  | Instance_of (tested, class_expression, name, position) ->
    print_node printer ~parent ~field "InstanceOf";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" tested;
    print_expression printer ~parent:id ~field:"2" class_expression;
    print_text printer ~parent:id ~field:"3" name;
    print_place printer ~parent:id ~field:"4" position

and print_call printer ~parent ~field ~kind ~callee ~arguments ~position =
  print_node printer ~parent ~field kind;
  let id = printer.last_node in
  print_expression printer ~parent:id ~field:"1" callee;
  print_elements printer ~parent:id ~field:"2" arguments;
  print_place printer ~parent:id ~field:"3" position

and print_elements printer ~parent ~field elements =
  elements |> List.iter (fun (element : Ast.element) ->
      match element with
      | Single expression ->
        print_node printer ~parent ~field "Single";
        print_expression printer ~parent:printer.last_node ~field:"1" expression
      | Spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_spread printer ~parent ~field ~expression ~position =
  print_node printer ~parent ~field "Spread";
  let id = printer.last_node in
  print_expression printer ~parent:id ~field:"1" expression;
  print_place printer ~parent:id ~field:"2" position

and print_expressions printer ~parent ~field expressions =
  expressions |> List.iter (fun expression -> print_expression printer ~parent ~field expression)

and print_function printer ~parent ~field
    ({ name = function_name; parameters = { names = parameter_names; binding }; names = function_names; statements = function_statements; captures = function_captures; form = function_form; position = function_position } :
      Ast.function_definition) =
  print_node printer ~parent ~field "FunctionDefinition";
  let id = printer.last_node in
  print_text printer ~parent:id ~field:"name" (Option.value function_name ~default:"");
  print_texts printer ~parent:id ~field:"parameters" parameter_names;
  print_parameter_binding printer ~parent:id ~field:"binding" binding;
  print_texts printer ~parent:id ~field:"names" function_names;
  print_statements printer ~parent:id ~field:"statements" function_statements;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text function_captures ];
  let form_text = match function_form with Ordinary -> "Ordinary" | Makes_instances -> "MakesInstances" | Method -> "Method" in
  print_attribute printer ~parent:id ~field:"form" [ form_text ];
  print_place printer ~parent:id ~field:"at" function_position

and print_parameter_binding printer ~parent ~field (binding : Ast.parameter_binding) =
  match binding with
  | Plain -> print_node printer ~parent ~field "Plain"
  | Patterned { items; rest } ->
    print_node printer ~parent ~field "Patterned";
    let id = printer.last_node in
    items |> List.iter (fun ({ pattern; default } : Ast.defaulted_pattern) ->
        print_node printer ~parent:id ~field:"items" "Parameter";
        let item_id = printer.last_node in
        print_pattern printer ~parent:item_id ~field:"pattern" pattern;
        print_default printer ~parent:item_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"rest" rest

and print_rest printer ~parent ~field (rest : Ast.pattern option) =
  match rest with
  | Some inner ->
    print_node printer ~parent ~field "RestOf";
    print_pattern printer ~parent:printer.last_node ~field:"1" inner
  | None -> print_node printer ~parent ~field "NoRest"

and print_index printer ~parent ~field ~kind ~receiver ~index ~position =
  print_node printer ~parent ~field kind;
  let id = printer.last_node in
  print_expression printer ~parent:id ~field:"1" receiver;
  print_expression printer ~parent:id ~field:"2" index;
  print_place printer ~parent:id ~field:"3" position

and print_member printer ~parent ~field ~kind ~receiver ~name ~position =
  print_node printer ~parent ~field kind;
  let id = printer.last_node in
  print_expression printer ~parent:id ~field:"1" receiver;
  print_text printer ~parent:id ~field:"2" name;
  print_place printer ~parent:id ~field:"3" position

and print_object_parts printer ~parent ~field parts =
  parts |> List.iter (fun (part : Ast.object_part) ->
      match part with
      | Field { key = property_key; value = property_value } ->
        print_node printer ~parent ~field "Field";
        print_node printer ~parent:printer.last_node ~field:"1" "Property";
        let id = printer.last_node in
        print_text printer ~parent:id ~field:"key" property_key;
        print_expression printer ~parent:id ~field:"value" property_value
      | Object_spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_target printer ~parent ~field (target : Ast.target) =
  match target with
  | To_name (name, slot, position) -> print_name printer ~parent ~field ~kind:"ToName" ~name ~slot ~position
  | To_member (receiver, name) ->
    print_node printer ~parent ~field "ToMember";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" receiver;
    print_text printer ~parent:id ~field:"2" name
  | To_index (receiver, index) ->
    print_node printer ~parent ~field "ToIndex";
    let id = printer.last_node in
    print_expression printer ~parent:id ~field:"1" receiver;
    print_expression printer ~parent:id ~field:"2" index

and print_declarator printer ~parent ~field ({ pattern = declarator_pattern; init = declarator_init; position = declarator_position } : Ast.declarator) =
  print_node printer ~parent ~field "Declarator";
  let id = printer.last_node in
  print_pattern printer ~parent:id ~field:"pattern" declarator_pattern;
  (match declarator_init with
   | Some expression ->
     print_node printer ~parent:id ~field:"init" "Initialized";
     print_expression printer ~parent:printer.last_node ~field:"1" expression
   | None -> print_node printer ~parent:id ~field:"init" "Uninitialized");
  print_place printer ~parent:id ~field:"at" declarator_position

(* The program's tree, or the parser's fault, after the format's header. *)
let lines_of (parsed : (Ast.program, Lexer.fault) result) =
  match parsed with
  | Ok program ->
    let printer = { out = Buffer.create 65536; last_node = 0 } in
    Buffer.add_string printer.out (header ^ "\n");
    print_block printer ~parent:0 ~field:"program" program;
    Buffer.contents printer.out
  | Error fault -> header ^ "\n" ^ fault_line fault

(* The resolved tree's text, as kava's `tree` mode prints it: the core
   library's globals only. *)
let resolved_lines_of text = lines_of (Front_end.program_of text Ast.Core)
