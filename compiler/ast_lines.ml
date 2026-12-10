(* Cut over from the transpiler's output for js/roc/AstLines.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

(* The tree printer: a program's tree, or the parser's fault, as the lines
   of the `kava-tree 1` format the tree oracles hold (AstLines.roc's header
   says the format). A node's line is `n <under> <field> <kind>` and makes
   the next node; an attribute's is `a <under> <field> <parts...>`; fields
   are tab-separated, and `under` is the parent node's number (0 for the
   root).

   Every printer writes into one Buffer and counts the nodes as it goes:
   `lines.count` is the last node's number, so a printer reads it right
   after printing a node to number that node's children. *)

open Roc

(* The lines so far, and how many nodes they hold: the last node's number. *)
type lines = { out : Buffer.t; mutable count : int }

let header = "kava-tree 1"

(* One line: its tag (`n` or `a`), under which node, as which field, then
   its parts, tab-separated. *)
let add_line lines tag ~under ~field parts =
  let out = lines.out in
  Buffer.add_string out tag;
  Buffer.add_char out '\t';
  Buffer.add_string out (string_of_int under);
  Buffer.add_char out '\t';
  Buffer.add_string out field;
  List.iter
    (fun part ->
      Buffer.add_char out '\t';
      Buffer.add_string out part)
    parts;
  Buffer.add_char out '\n'

(* A node's line: the next node, of kind [kind]. *)
let lines_with_node lines ~under ~field kind =
  add_line lines "n" ~under ~field [ kind ];
  lines.count <- lines.count + 1

(* An attribute's line: of node [under], its value's parts. *)
let lines_with_attribute lines ~under ~field parts = add_line lines "a" ~under ~field parts

let lines_with_text lines ~under ~field text = lines_with_attribute lines ~under ~field [ Token_lines.escaped_text text ]

let lines_with_texts lines ~under ~field texts = Rlist.iter texts (fun text -> lines_with_text lines ~under ~field text)

let lines_with_place lines ~under ~field ({ line; column } : Lexer.source_position) =
  lines_with_attribute lines ~under ~field [ string_of_int line; string_of_int column ]

let lines_with_numbers lines ~under ~field numbers =
  Rlist.iter numbers (fun number -> lines_with_attribute lines ~under ~field [ string_of_int number ])

let lines_with_scoping lines ~under ~field (scoping : Ast.scoping) =
  match scoping with
  | Scoped names ->
    lines_with_node lines ~under ~field "Scoped";
    lines_with_texts lines ~under:lines.count ~field:"1" names
  | Unscoped -> lines_with_node lines ~under ~field "Unscoped"

let capture_text (capture : Ast.capture) = match capture with Captures -> "Captures" | Captures_nothing -> "CapturesNothing"

let slot_parts (slot : Ast.slot) =
  match slot with
  | Unresolved -> [ "Unresolved" ]
  | Local { hops; index } -> [ "Local"; string_of_int hops; string_of_int index ]
  | Global index -> [ "Global"; string_of_int index ]
  | Undeclared -> [ "Undeclared" ]

(* A name, read (`Name`) or written (`ToName`): its text, slot and place. *)
let lines_with_name lines ~under ~field ~kind ~name ~slot ~position =
  lines_with_node lines ~under ~field kind;
  let id = lines.count in
  lines_with_text lines ~under:id ~field:"1" name;
  lines_with_attribute lines ~under:id ~field:"2" (slot_parts slot);
  lines_with_place lines ~under:id ~field:"3" position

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

let label_parts (label : Ast.label) = match label with Unlabelled -> [ "Unlabelled" ] | Named number -> [ "Named"; string_of_int number ]

let rec lines_with_block lines ~under ~field ({ block_statements; block_scoping; block_capture } : Ast.block) =
  lines_with_node lines ~under ~field "Block";
  let id = lines.count in
  lines_with_statements lines ~under:id ~field:"statements" block_statements;
  lines_with_scoping lines ~under:id ~field:"scoping" block_scoping;
  lines_with_attribute lines ~under:id ~field:"capture" [ capture_text block_capture ]

and lines_with_statements lines ~under ~field statements =
  Rlist.iter statements (fun statement -> lines_with_statement lines ~under ~field statement)

(* A workhorse: one case a statement kind, each the node and its children in
   the format's order. *)
and lines_with_statement lines ~under ~field (statement : Ast.statement) =
  match statement with
  | Expression expression ->
    lines_with_node lines ~under ~field "Expression";
    lines_with_expression lines ~under:lines.count ~field:"1" expression
  | Declare (binding, declarators) ->
    lines_with_node lines ~under ~field "Declare";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ binding_text binding ];
    Rlist.iter declarators (fun declarator -> lines_with_declarator lines ~under:id ~field:"2" declarator)
  | Function_declaration (definition, slot) ->
    lines_with_node lines ~under ~field "FunctionDeclaration";
    let id = lines.count in
    lines_with_function lines ~under:id ~field:"1" definition;
    lines_with_attribute lines ~under:id ~field:"2" (slot_parts slot)
  | If (test, consequent, alternate) ->
    lines_with_node lines ~under ~field "If";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" test;
    lines_with_statement lines ~under:id ~field:"2" consequent;
    lines_with_statement lines ~under:id ~field:"3" alternate
  | While { while_test; while_body; while_order; while_labels } ->
    lines_with_node lines ~under ~field "While";
    lines_with_node lines ~under:lines.count ~field:"1" "WhileLoop";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"test" while_test;
    lines_with_statement lines ~under:id ~field:"body" while_body;
    let order_text = match while_order with Test_first -> "TestFirst" | Test_after -> "TestAfter" in
    lines_with_attribute lines ~under:id ~field:"order" [ order_text ];
    lines_with_numbers lines ~under:id ~field:"labels" while_labels
  | For { for_labels; for_names; for_init; for_test; for_update; for_body; for_capture } ->
    lines_with_node lines ~under ~field "For";
    lines_with_node lines ~under:lines.count ~field:"1" "ForLoop";
    let id = lines.count in
    lines_with_numbers lines ~under:id ~field:"labels" for_labels;
    lines_with_texts lines ~under:id ~field:"names" for_names;
    lines_with_statement lines ~under:id ~field:"init" for_init;
    (match for_test with
     | Tested expression ->
       lines_with_node lines ~under:id ~field:"test" "Tested";
       lines_with_expression lines ~under:lines.count ~field:"1" expression
     | Always -> lines_with_node lines ~under:id ~field:"test" "Always");
    (match for_update with
     | Updated expression ->
       lines_with_node lines ~under:id ~field:"update" "Updated";
       lines_with_expression lines ~under:lines.count ~field:"1" expression
     | No_update -> lines_with_node lines ~under:id ~field:"update" "NoUpdate");
    lines_with_statement lines ~under:id ~field:"body" for_body;
    lines_with_attribute lines ~under:id ~field:"capture" [ capture_text for_capture ]
  | For_of { for_of_labels; for_of_binding; for_of_pattern; for_of_names; for_of_iterable; for_of_body; for_of_capture; for_of_position } ->
    lines_with_node lines ~under ~field "ForOf";
    lines_with_node lines ~under:lines.count ~field:"1" "ForOfLoop";
    let id = lines.count in
    lines_with_numbers lines ~under:id ~field:"labels" for_of_labels;
    lines_with_attribute lines ~under:id ~field:"binding" [ binding_text for_of_binding ];
    lines_with_pattern lines ~under:id ~field:"pattern" for_of_pattern;
    lines_with_texts lines ~under:id ~field:"names" for_of_names;
    lines_with_expression lines ~under:id ~field:"iterable" for_of_iterable;
    lines_with_statement lines ~under:id ~field:"body" for_of_body;
    lines_with_attribute lines ~under:id ~field:"capture" [ capture_text for_of_capture ];
    lines_with_place lines ~under:id ~field:"at" for_of_position
  | Block_statement inner ->
    lines_with_node lines ~under ~field "BlockStatement";
    lines_with_block lines ~under:lines.count ~field:"1" inner
  | Return expression ->
    lines_with_node lines ~under ~field "Return";
    lines_with_expression lines ~under:lines.count ~field:"1" expression
  | Throw (expression, at) ->
    lines_with_node lines ~under ~field "Throw";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" expression;
    lines_with_place lines ~under:id ~field:"2" at
  | Try { block; handler; finalizer } ->
    lines_with_node lines ~under ~field "Try";
    lines_with_node lines ~under:lines.count ~field:"1" "TryStatement";
    let id = lines.count in
    lines_with_block lines ~under:id ~field:"block" block;
    (match handler with
     | Caught clause ->
       lines_with_node lines ~under:id ~field:"handler" "Caught";
       lines_with_catch_clause lines ~under:lines.count ~field:"1" clause
     | Uncaught -> lines_with_node lines ~under:id ~field:"handler" "Uncaught");
    (match finalizer with
     | Finally finally_block ->
       lines_with_node lines ~under:id ~field:"finalizer" "Finally";
       lines_with_block lines ~under:lines.count ~field:"1" finally_block
     | No_finally -> lines_with_node lines ~under:id ~field:"finalizer" "NoFinally")
  | Switch { switch_discriminant; switch_cases; switch_scoping; switch_capture } ->
    lines_with_node lines ~under ~field "Switch";
    lines_with_node lines ~under:lines.count ~field:"1" "SwitchStatement";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"discriminant" switch_discriminant;
    Rlist.iter switch_cases (fun ({ case_test; case_statements } : Ast.case) ->
        lines_with_node lines ~under:id ~field:"cases" "Case";
        let case_id = lines.count in
        (match case_test with
         | Matches expression ->
           lines_with_node lines ~under:case_id ~field:"test" "Matches";
           lines_with_expression lines ~under:lines.count ~field:"1" expression
         | Otherwise -> lines_with_node lines ~under:case_id ~field:"test" "Otherwise");
        lines_with_statements lines ~under:case_id ~field:"statements" case_statements);
    lines_with_scoping lines ~under:id ~field:"scoping" switch_scoping;
    lines_with_attribute lines ~under:id ~field:"capture" [ capture_text switch_capture ]
  | Break label ->
    lines_with_node lines ~under ~field "Break";
    lines_with_attribute lines ~under:lines.count ~field:"1" (label_parts label)
  | Continue label ->
    lines_with_node lines ~under ~field "Continue";
    lines_with_attribute lines ~under:lines.count ~field:"1" (label_parts label)
  | Labelled (number, inner) ->
    lines_with_node lines ~under ~field "Labelled";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ string_of_int number ];
    lines_with_statement lines ~under:id ~field:"2" inner
  | Empty -> lines_with_node lines ~under ~field "Empty"

and lines_with_catch_clause lines ~under ~field ({ catch_parameter; catch_names; catch_body; catch_capture; catch_position } : Ast.catch_clause) =
  lines_with_node lines ~under ~field "CatchClause";
  let id = lines.count in
  (match catch_parameter with
   | Bound bound ->
     lines_with_node lines ~under:id ~field:"parameter" "Bound";
     lines_with_pattern lines ~under:lines.count ~field:"1" bound
   | Unbound -> lines_with_node lines ~under:id ~field:"parameter" "Unbound");
  lines_with_texts lines ~under:id ~field:"names" catch_names;
  lines_with_block lines ~under:id ~field:"body" catch_body;
  lines_with_attribute lines ~under:id ~field:"capture" [ capture_text catch_capture ];
  lines_with_place lines ~under:id ~field:"at" catch_position

and lines_with_pattern lines ~under ~field (pattern : Ast.pattern) =
  match pattern with
  | Leaf target ->
    lines_with_node lines ~under ~field "Leaf";
    lines_with_target lines ~under:lines.count ~field:"1" target
  | Array_pattern (items, rest) ->
    lines_with_node lines ~under ~field "ArrayPattern";
    let id = lines.count in
    Rlist.iter items (fun (item : Ast.array_item) ->
        match item with
        | Hole -> lines_with_node lines ~under:id ~field:"1" "Hole"
        | Item (inner, default) ->
          lines_with_node lines ~under:id ~field:"1" "Item";
          let item_id = lines.count in
          lines_with_pattern lines ~under:item_id ~field:"1" inner;
          lines_with_default lines ~under:item_id ~field:"2" default);
    lines_with_rest lines ~under:id ~field:"2" rest
  | Object_pattern (properties, rest) ->
    lines_with_node lines ~under ~field "ObjectPattern";
    let id = lines.count in
    Rlist.iter properties (fun ({ property_pattern_key; property_pattern_pattern; property_pattern_default } : Ast.property_pattern) ->
        lines_with_node lines ~under:id ~field:"1" "PropertyPattern";
        let property_id = lines.count in
        lines_with_text lines ~under:property_id ~field:"key" property_pattern_key;
        lines_with_pattern lines ~under:property_id ~field:"pattern" property_pattern_pattern;
        lines_with_default lines ~under:property_id ~field:"default" property_pattern_default);
    lines_with_rest lines ~under:id ~field:"2" rest

and lines_with_default lines ~under ~field (default : Ast.default) =
  match default with
  | Defaulted expression ->
    lines_with_node lines ~under ~field "Defaulted";
    lines_with_expression lines ~under:lines.count ~field:"1" expression
  | No_default -> lines_with_node lines ~under ~field "NoDefault"

(* A workhorse: one case an expression kind, as lines_with_statement. *)
and lines_with_expression lines ~under ~field (expression : Ast.expression) =
  match expression with
  | Number (number, spelling) ->
    lines_with_node lines ~under ~field "Number";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ Token_lines.f64_bits number ];
    lines_with_attribute lines ~under:id ~field:"2" [ Token_lines.spelling_text spelling ]
  | Text text ->
    lines_with_node lines ~under ~field "Text";
    lines_with_text lines ~under:lines.count ~field:"1" text
  | Template (pieces, substitutions, places) ->
    lines_with_node lines ~under ~field "Template";
    let id = lines.count in
    lines_with_texts lines ~under:id ~field:"1" pieces;
    lines_with_expressions lines ~under:id ~field:"2" substitutions;
    Rlist.iter places (fun place -> lines_with_place lines ~under:id ~field:"3" place)
  | Boolean truth ->
    lines_with_node lines ~under ~field "Boolean";
    lines_with_attribute lines ~under:lines.count ~field:"1" [ (if truth then "True" else "False") ]
  | Null -> lines_with_node lines ~under ~field "Null"
  | Undefined -> lines_with_node lines ~under ~field "Undefined"
  | Name (name, slot, at) -> lines_with_name lines ~under ~field ~kind:"Name" ~name ~slot ~position:at
  | Array_lit (items, at) ->
    lines_with_node lines ~under ~field "ArrayLit";
    let id = lines.count in
    lines_with_elements lines ~under:id ~field:"1" items;
    lines_with_place lines ~under:id ~field:"2" at
  | Object_lit parts ->
    lines_with_node lines ~under ~field "ObjectLit";
    lines_with_object_parts lines ~under:lines.count ~field:"1" parts
  | Unary (operator, operand, at) ->
    lines_with_node lines ~under ~field "Unary";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ unary_text operator ];
    lines_with_expression lines ~under:id ~field:"2" operand;
    lines_with_place lines ~under:id ~field:"3" at
  | Binary (operator, left, right, at) ->
    lines_with_node lines ~under ~field "Binary";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ binary_text operator ];
    lines_with_expression lines ~under:id ~field:"2" left;
    lines_with_expression lines ~under:id ~field:"3" right;
    lines_with_place lines ~under:id ~field:"4" at
  | Logical (operator, left, right) ->
    lines_with_node lines ~under ~field "Logical";
    let id = lines.count in
    lines_with_attribute lines ~under:id ~field:"1" [ logical_text operator ];
    lines_with_expression lines ~under:id ~field:"2" left;
    lines_with_expression lines ~under:id ~field:"3" right
  | Conditional (test, consequent, alternate) ->
    lines_with_node lines ~under ~field "Conditional";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" test;
    lines_with_expression lines ~under:id ~field:"2" consequent;
    lines_with_expression lines ~under:id ~field:"3" alternate
  | Assign (written, operator, assigned, at) ->
    lines_with_node lines ~under ~field "Assign";
    let id = lines.count in
    lines_with_target lines ~under:id ~field:"1" written;
    lines_with_attribute lines ~under:id ~field:"2" (assignment_parts operator);
    lines_with_expression lines ~under:id ~field:"3" assigned;
    lines_with_place lines ~under:id ~field:"4" at
  | Update (written, step, fixity, at) ->
    lines_with_node lines ~under ~field "Update";
    let id = lines.count in
    lines_with_target lines ~under:id ~field:"1" written;
    lines_with_attribute lines ~under:id ~field:"2" [ (match step with Increment -> "Increment" | Decrement -> "Decrement") ];
    lines_with_attribute lines ~under:id ~field:"3" [ (match fixity with Prefix -> "Prefix" | Postfix -> "Postfix") ];
    lines_with_place lines ~under:id ~field:"4" at
  | Member (object_, name, at) -> lines_with_member lines ~under ~field ~kind:"Member" ~object_ ~name ~position:at
  | Index (object_, index, at) -> lines_with_index lines ~under ~field ~kind:"Index" ~object_ ~index ~position:at
  | Call (callee, arguments, at) -> lines_with_call lines ~under ~field ~kind:"Call" ~callee ~arguments ~position:at
  | Optional_member (object_, name, at) -> lines_with_member lines ~under ~field ~kind:"OptionalMember" ~object_ ~name ~position:at
  | Optional_index (object_, index, at) -> lines_with_index lines ~under ~field ~kind:"OptionalIndex" ~object_ ~index ~position:at
  | Optional_call (callee, arguments, at) -> lines_with_call lines ~under ~field ~kind:"OptionalCall" ~callee ~arguments ~position:at
  | Chain inner ->
    lines_with_node lines ~under ~field "Chain";
    lines_with_expression lines ~under:lines.count ~field:"1" inner
  | Function definition ->
    lines_with_node lines ~under ~field "Function";
    lines_with_function lines ~under:lines.count ~field:"1" definition
  | Destructure (written, assigned, at) ->
    lines_with_node lines ~under ~field "Destructure";
    let id = lines.count in
    lines_with_pattern lines ~under:id ~field:"1" written;
    lines_with_expression lines ~under:id ~field:"2" assigned;
    lines_with_place lines ~under:id ~field:"3" at
  | New (callee, arguments, at) -> lines_with_call lines ~under ~field ~kind:"New" ~callee ~arguments ~position:at
  | Instance (classes, methods) ->
    lines_with_node lines ~under ~field "Instance";
    let id = lines.count in
    lines_with_texts lines ~under:id ~field:"1" classes;
    lines_with_expression lines ~under:id ~field:"2" methods
  | Instance_of (tested, class_, name, at) ->
    lines_with_node lines ~under ~field "InstanceOf";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" tested;
    lines_with_expression lines ~under:id ~field:"2" class_;
    lines_with_text lines ~under:id ~field:"3" name;
    lines_with_place lines ~under:id ~field:"4" at

and lines_with_call lines ~under ~field ~kind ~callee ~arguments ~position =
  lines_with_node lines ~under ~field kind;
  let id = lines.count in
  lines_with_expression lines ~under:id ~field:"1" callee;
  lines_with_elements lines ~under:id ~field:"2" arguments;
  lines_with_place lines ~under:id ~field:"3" position

and lines_with_elements lines ~under ~field elements =
  Rlist.iter elements (fun (element : Ast.element) ->
      match element with
      | Single expression ->
        lines_with_node lines ~under ~field "Single";
        lines_with_expression lines ~under:lines.count ~field:"1" expression
      | Spread (expression, at) -> lines_with_spread lines ~under ~field ~expression ~position:at)

and lines_with_spread lines ~under ~field ~expression ~position =
  lines_with_node lines ~under ~field "Spread";
  let id = lines.count in
  lines_with_expression lines ~under:id ~field:"1" expression;
  lines_with_place lines ~under:id ~field:"2" position

and lines_with_expressions lines ~under ~field expressions =
  Rlist.iter expressions (fun expression -> lines_with_expression lines ~under ~field expression)

and lines_with_function lines ~under ~field
    ({ function_name; function_parameters; function_binding; function_names; function_statements; function_capture; function_form; function_position } :
      Ast.function_definition) =
  lines_with_node lines ~under ~field "FunctionDefinition";
  let id = lines.count in
  lines_with_text lines ~under:id ~field:"name" function_name;
  lines_with_texts lines ~under:id ~field:"parameters" function_parameters;
  lines_with_parameter_binding lines ~under:id ~field:"binding" function_binding;
  lines_with_texts lines ~under:id ~field:"names" function_names;
  lines_with_statements lines ~under:id ~field:"statements" function_statements;
  lines_with_attribute lines ~under:id ~field:"capture" [ capture_text function_capture ];
  let form_text = match function_form with Ordinary -> "Ordinary" | Makes_instances -> "MakesInstances" | Method -> "Method" in
  lines_with_attribute lines ~under:id ~field:"form" [ form_text ];
  lines_with_place lines ~under:id ~field:"at" function_position

and lines_with_parameter_binding lines ~under ~field (binding : Ast.parameter_binding) =
  match binding with
  | Plain -> lines_with_node lines ~under ~field "Plain"
  | Patterned { items; rest } ->
    lines_with_node lines ~under ~field "Patterned";
    let id = lines.count in
    Rlist.iter items (fun ({ parameter_pattern; parameter_default } : Ast.parameter) ->
        lines_with_node lines ~under:id ~field:"items" "Parameter";
        let item_id = lines.count in
        lines_with_pattern lines ~under:item_id ~field:"pattern" parameter_pattern;
        lines_with_default lines ~under:item_id ~field:"default" parameter_default);
    lines_with_rest lines ~under:id ~field:"rest" rest

and lines_with_rest lines ~under ~field (rest : Ast.rest) =
  match rest with
  | Rest_of inner ->
    lines_with_node lines ~under ~field "RestOf";
    lines_with_pattern lines ~under:lines.count ~field:"1" inner
  | No_rest -> lines_with_node lines ~under ~field "NoRest"

and lines_with_index lines ~under ~field ~kind ~object_ ~index ~position =
  lines_with_node lines ~under ~field kind;
  let id = lines.count in
  lines_with_expression lines ~under:id ~field:"1" object_;
  lines_with_expression lines ~under:id ~field:"2" index;
  lines_with_place lines ~under:id ~field:"3" position

and lines_with_member lines ~under ~field ~kind ~object_ ~name ~position =
  lines_with_node lines ~under ~field kind;
  let id = lines.count in
  lines_with_expression lines ~under:id ~field:"1" object_;
  lines_with_text lines ~under:id ~field:"2" name;
  lines_with_place lines ~under:id ~field:"3" position

and lines_with_object_parts lines ~under ~field parts =
  Rlist.iter parts (fun (part : Ast.object_part) ->
      match part with
      | Field { property_key; property_value } ->
        lines_with_node lines ~under ~field "Field";
        lines_with_node lines ~under:lines.count ~field:"1" "Property";
        let id = lines.count in
        lines_with_text lines ~under:id ~field:"key" property_key;
        lines_with_expression lines ~under:id ~field:"value" property_value
      | Object_spread (expression, at) -> lines_with_spread lines ~under ~field ~expression ~position:at)

and lines_with_target lines ~under ~field (target : Ast.target) =
  match target with
  | To_name (name, slot, at) -> lines_with_name lines ~under ~field ~kind:"ToName" ~name ~slot ~position:at
  | To_member (object_, name) ->
    lines_with_node lines ~under ~field "ToMember";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" object_;
    lines_with_text lines ~under:id ~field:"2" name
  | To_index (object_, index) ->
    lines_with_node lines ~under ~field "ToIndex";
    let id = lines.count in
    lines_with_expression lines ~under:id ~field:"1" object_;
    lines_with_expression lines ~under:id ~field:"2" index

and lines_with_declarator lines ~under ~field ({ declarator_pattern; declarator_init; declarator_position } : Ast.declarator) =
  lines_with_node lines ~under ~field "Declarator";
  let id = lines.count in
  lines_with_pattern lines ~under:id ~field:"pattern" declarator_pattern;
  (match declarator_init with
   | Initialized expression ->
     lines_with_node lines ~under:id ~field:"init" "Initialized";
     lines_with_expression lines ~under:lines.count ~field:"1" expression
   | Uninitialized -> lines_with_node lines ~under:id ~field:"init" "Uninitialized");
  lines_with_place lines ~under:id ~field:"at" declarator_position

(* The program's tree, or the parser's fault, after the format's header. *)
let lines_of (parsed : (Ast.program, Lexer.fault) result) =
  match parsed with
  | Ok program ->
    let lines = { out = Buffer.create 65536; count = 0 } in
    Buffer.add_string lines.out (header ^ "\n");
    lines_with_block lines ~under:0 ~field:"program" program;
    Buffer.contents lines.out
  | Error fault -> header ^ "\n" ^ Token_lines.fault_line fault

let unresolved_lines_of text = lines_of (Parser.unresolved_program_of text)
