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
   print_node gives the node's number, which its children name as their
   parent; print_leaf prints a node that has none. *)

(* The lines printed so far, and the last node's number (print_node's
   alone to read and move). *)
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

(* A node's line, of kind [kind]: the next node, whose number it gives. *)
let print_node printer ~parent ~field kind =
  add_line printer "n" ~parent ~field [ kind ];
  printer.last_node <- printer.last_node + 1;
  printer.last_node

(* A node with no children: its line alone. *)
let print_leaf printer ~parent ~field kind = ignore (print_node printer ~parent ~field kind : int)

(* An attribute's line: of node [parent], its value's parts. *)
let print_attribute printer ~parent ~field parts = add_line printer "a" ~parent ~field parts

let print_text printer ~parent ~field text = print_attribute printer ~parent ~field [ escaped_text text ]

let print_texts printer ~parent ~field texts = texts |> List.iter (fun text -> print_text printer ~parent ~field text)

let print_place printer ~parent ~field ({ line; column } : Lexer.source_position) =
  print_attribute printer ~parent ~field [ string_of_int line; string_of_int column ]

let print_numbers printer ~parent ~field numbers =
  numbers |> List.iter (fun number -> print_attribute printer ~parent ~field [ string_of_int number ])

(* A scope as the format spells it: `Scoped` with its names, or `Unscoped`. *)
let print_scope printer ~parent ~field (scope : string list option) =
  match scope with
  | Some names ->
    let id = print_node printer ~parent ~field "Scoped" in
    print_texts printer ~parent:id ~field:"1" names
  | None -> print_leaf printer ~parent ~field "Unscoped"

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
  let id = print_node printer ~parent ~field kind in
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

let rec print_block printer ~parent ~field ({ statements = block_statements; scope = block_scope; captures = block_captures } : Ast.block) =
  let id = print_node printer ~parent ~field "Block" in
  print_statements printer ~parent:id ~field:"statements" block_statements;
  print_scope printer ~parent:id ~field:"scoping" (Option.map (fun (declared : Ast.scope) -> declared.names) block_scope);
  print_attribute printer ~parent:id ~field:"capture" [ capture_text block_captures ]

and print_statements printer ~parent ~field statements =
  statements |> List.iter (fun statement -> print_statement printer ~parent ~field statement)

(* A workhorse: one case a statement kind, each the node and its children in
   the format's order. *)
and print_statement printer ~parent ~field (statement : Ast.statement) =
  match statement with
  | Expression expression ->
    let id = print_node printer ~parent ~field "Expression" in
    print_expression printer ~parent:id ~field:"1" expression
  | Declare (binding, declarators) ->
    let id = print_node printer ~parent ~field "Declare" in
    print_attribute printer ~parent:id ~field:"1" [ binding_text binding ];
    declarators |> List.iter (fun declarator -> print_declarator printer ~parent:id ~field:"2" declarator)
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
    print_statement printer ~parent:id ~field:"body" while_body;
    let order_text = match while_order with Test_first -> "TestFirst" | Test_after -> "TestAfter" in
    print_attribute printer ~parent:id ~field:"order" [ order_text ];
    print_numbers printer ~parent:id ~field:"labels" while_labels
  | For { labels = for_labels; names = for_names; init = for_init; test = for_test; update = for_update; body = for_body; captures = for_captures } ->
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
     | Some expression ->
       let id = print_node printer ~parent:id ~field:"update" "Updated" in
       print_expression printer ~parent:id ~field:"1" expression
     | None -> print_leaf printer ~parent:id ~field:"update" "NoUpdate");
    print_statement printer ~parent:id ~field:"body" for_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_captures ]
  | For_of { labels = for_of_labels; binding = for_of_binding; pattern = for_of_pattern; names = for_of_names; iterable = for_of_iterable; body = for_of_body; captures = for_of_captures; position = for_of_position } ->
    let id = print_node printer ~parent ~field "ForOf" in
    let id = print_node printer ~parent:id ~field:"1" "ForOfLoop" in
    print_numbers printer ~parent:id ~field:"labels" for_of_labels;
    print_attribute printer ~parent:id ~field:"binding" [ binding_text for_of_binding ];
    print_pattern printer ~parent:id ~field:"pattern" for_of_pattern;
    print_texts printer ~parent:id ~field:"names" for_of_names;
    print_expression printer ~parent:id ~field:"iterable" for_of_iterable;
    print_statement printer ~parent:id ~field:"body" for_of_body;
    print_attribute printer ~parent:id ~field:"capture" [ capture_text for_of_captures ];
    print_place printer ~parent:id ~field:"at" for_of_position
  | Block_statement inner ->
    let id = print_node printer ~parent ~field "BlockStatement" in
    print_block printer ~parent:id ~field:"1" inner
  | Return expression ->
    let id = print_node printer ~parent ~field "Return" in
    print_expression printer ~parent:id ~field:"1" expression
  | Throw (expression, position) ->
    let id = print_node printer ~parent ~field "Throw" in
    print_expression printer ~parent:id ~field:"1" expression;
    print_place printer ~parent:id ~field:"2" position
  | Try { block; handler; finalizer } ->
    let id = print_node printer ~parent ~field "Try" in
    let id = print_node printer ~parent:id ~field:"1" "TryStatement" in
    print_block printer ~parent:id ~field:"block" block;
    (match handler with
     | Some clause ->
       let id = print_node printer ~parent:id ~field:"handler" "Caught" in
       print_catch_clause printer ~parent:id ~field:"1" clause
     | None -> print_leaf printer ~parent:id ~field:"handler" "Uncaught");
    (match finalizer with
     | Some finally_block ->
       let id = print_node printer ~parent:id ~field:"finalizer" "Finally" in
       print_block printer ~parent:id ~field:"1" finally_block
     | None -> print_leaf printer ~parent:id ~field:"finalizer" "NoFinally")
  | Switch { discriminant = switch_discriminant; cases = switch_cases; scope = switch_scope; captures = switch_captures } ->
    let id = print_node printer ~parent ~field "Switch" in
    let id = print_node printer ~parent:id ~field:"1" "SwitchStatement" in
    print_expression printer ~parent:id ~field:"discriminant" switch_discriminant;
    switch_cases |> List.iter (fun ({ test = case_test; statements = case_statements } : Ast.case) ->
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

and print_catch_clause printer ~parent ~field ({ bound = catch_bound; body = catch_body; captures = catch_captures; position = catch_position } : Ast.catch_clause) =
  let id = print_node printer ~parent ~field "CatchClause" in
  (match catch_bound with
   | Some (bound, _) ->
     let id = print_node printer ~parent:id ~field:"parameter" "Bound" in
     print_pattern printer ~parent:id ~field:"1" bound
   | None -> print_leaf printer ~parent:id ~field:"parameter" "Unbound");
  print_texts printer ~parent:id ~field:"names" (match catch_bound with Some (_, declared) -> declared.names | None -> []);
  print_block printer ~parent:id ~field:"body" catch_body;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text catch_captures ];
  print_place printer ~parent:id ~field:"at" catch_position

and print_pattern printer ~parent ~field (pattern : Ast.pattern) =
  match pattern with
  | Leaf target ->
    let id = print_node printer ~parent ~field "Leaf" in
    print_target printer ~parent:id ~field:"1" target
  | Array_pattern (items, rest) ->
    let id = print_node printer ~parent ~field "ArrayPattern" in
    items |> List.iter (fun (item : Ast.array_item) ->
        match item with
        | Hole -> print_leaf printer ~parent:id ~field:"1" "Hole"
        | Item { pattern; default } ->
          let item_id = print_node printer ~parent:id ~field:"1" "Item" in
          print_pattern printer ~parent:item_id ~field:"1" pattern;
          print_default printer ~parent:item_id ~field:"2" default);
    print_rest printer ~parent:id ~field:"2" rest
  | Object_pattern (properties, rest) ->
    let id = print_node printer ~parent ~field "ObjectPattern" in
    properties |> List.iter (fun ({ key = property_pattern_key; value = { pattern; default } } : Ast.property_pattern) ->
        let property_id = print_node printer ~parent:id ~field:"1" "PropertyPattern" in
        print_text printer ~parent:property_id ~field:"key" property_pattern_key;
        print_pattern printer ~parent:property_id ~field:"pattern" pattern;
        print_default printer ~parent:property_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"2" rest

and print_default printer ~parent ~field (default : Ast.expression option) =
  match default with
  | Some expression ->
    let id = print_node printer ~parent ~field "Defaulted" in
    print_expression printer ~parent:id ~field:"1" expression
  | None -> print_leaf printer ~parent ~field "NoDefault"

and print_expression printer ~parent ~field (expression : Ast.expression) = print_spine printer ~parent ~field expression []

(* The left spine (a binary or logical chain's left operands, a member,
   index or call chain's receivers, a Chain's inside) printed by a loop, so
   a chain as long as the program never deepens the stack: each spine
   node's lines before its left side are printed going down, and the rest
   of its lines, which come after its left side's, kept in [rests] as a
   function, innermost first; at the spine's foot, print_form prints the
   foot, then each rest is printed. The lines come in the order recursion
   gave them. *)
and print_spine printer ~parent ~field (expression : Ast.expression) (rests : (unit -> unit) list) =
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
  | Number _ | Text _ | Template _ | Boolean _ | Null | Undefined | Name _ | Array_lit _ | Object_lit _ | Unary _ | Conditional _ | Assign _
  | Update _ | Function _ | Destructure _ | New _ | Instance _ | Instance_of _ ->
    print_form printer ~parent ~field expression;
    List.iter (fun rest -> rest ()) rests

(* A workhorse: one case an expression kind, as print_statement; a spine
   node is print_spine's. *)
and print_form printer ~parent ~field (expression : Ast.expression) =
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
    (* The Roc's ObjectLit carries no place, so its `{`'s is not printed. *)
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
  | Assign { target = written; operator; value = assigned; position; operator_position = _ } ->
    let id = print_node printer ~parent ~field "Assign" in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" (assignment_parts operator);
    print_expression printer ~parent:id ~field:"3" assigned;
    print_place printer ~parent:id ~field:"4" position
  | Update { target = written; step; fixity; position; operator_position = _ } ->
    let id = print_node printer ~parent ~field "Update" in
    print_target printer ~parent:id ~field:"1" written;
    print_attribute printer ~parent:id ~field:"2" [ (match step with Increment -> "Increment" | Decrement -> "Decrement") ];
    print_attribute printer ~parent:id ~field:"3" [ (match fixity with Prefix -> "Prefix" | Postfix -> "Postfix") ];
    print_place printer ~parent:id ~field:"4" position
  | Function definition ->
    let id = print_node printer ~parent ~field "Function" in
    print_function printer ~parent:id ~field:"1" ~name_text:(Option.value ~default:"") definition
  | Destructure (written, assigned, position) ->
    let id = print_node printer ~parent ~field "Destructure" in
    print_pattern printer ~parent:id ~field:"1" written;
    print_expression printer ~parent:id ~field:"2" assigned;
    print_place printer ~parent:id ~field:"3" position
  | New (callee, arguments, position) -> print_call printer ~parent ~field ~kind:"New" ~callee ~arguments ~position []
  | Instance (classes, methods) ->
    let id = print_node printer ~parent ~field "Instance" in
    print_texts printer ~parent:id ~field:"1" classes;
    print_expression printer ~parent:id ~field:"2" methods
  | Instance_of (tested, class_expression, name, position) ->
    let id = print_node printer ~parent ~field "InstanceOf" in
    print_expression printer ~parent:id ~field:"1" tested;
    print_expression printer ~parent:id ~field:"2" class_expression;
    print_text printer ~parent:id ~field:"3" name;
    print_place printer ~parent:id ~field:"4" position

(* A call's lines (or `new`'s), its callee walked as print_spine walks a
   spine, [rests] after them. *)
and print_call printer ~parent ~field ~kind ~callee ~arguments ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" callee
    ((fun () ->
       print_elements printer ~parent:id ~field:"2" arguments;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

and print_elements printer ~parent ~field elements =
  elements |> List.iter (fun (element : Ast.element) ->
      match element with
      | Single expression ->
        let id = print_node printer ~parent ~field "Single" in
        print_expression printer ~parent:id ~field:"1" expression
      | Spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_spread printer ~parent ~field ~expression ~position =
  let id = print_node printer ~parent ~field "Spread" in
  print_expression printer ~parent:id ~field:"1" expression;
  print_place printer ~parent:id ~field:"2" position

and print_expressions printer ~parent ~field expressions =
  expressions |> List.iter (fun expression -> print_expression printer ~parent ~field expression)

(* A function, its name printed as [name_text] reads the shape's own name
   (a declaration's is a string; an expression's is None when anonymous,
   printed ""). *)
and print_function : 'name. printer -> parent:int -> field:string -> name_text:('name -> string) -> 'name Ast.function_shape -> unit =
 fun printer ~parent ~field ~name_text
    ({ name = function_name; parameters = { names = parameter_names; binding }; locals = function_locals; statements = function_statements; captures = function_captures; form = function_form; position = function_position } :
      _ Ast.function_shape) ->
  let id = print_node printer ~parent ~field "FunctionDefinition" in
  print_text printer ~parent:id ~field:"name" (name_text function_name);
  print_texts printer ~parent:id ~field:"parameters" (Long_lists.map (fun (parameter : Ast.parameter_name) -> parameter.name) parameter_names);
  print_parameter_binding printer ~parent:id ~field:"binding" binding;
  print_texts printer ~parent:id ~field:"names" function_locals;
  print_statements printer ~parent:id ~field:"statements" function_statements;
  print_attribute printer ~parent:id ~field:"capture" [ capture_text function_captures ];
  let form_text = match function_form with Ordinary -> "Ordinary" | Makes_instances -> "MakesInstances" | Method -> "Method" in
  print_attribute printer ~parent:id ~field:"form" [ form_text ];
  print_place printer ~parent:id ~field:"at" function_position

and print_parameter_binding printer ~parent ~field (binding : Ast.parameter_binding) =
  match binding with
  | Plain -> print_leaf printer ~parent ~field "Plain"
  | Patterned { items; rest } ->
    let id = print_node printer ~parent ~field "Patterned" in
    items |> List.iter (fun ({ pattern; default } : Ast.defaulted_pattern) ->
        let item_id = print_node printer ~parent:id ~field:"items" "Parameter" in
        print_pattern printer ~parent:item_id ~field:"pattern" pattern;
        print_default printer ~parent:item_id ~field:"default" default);
    print_rest printer ~parent:id ~field:"rest" rest

and print_rest printer ~parent ~field (rest : Ast.pattern option) =
  match rest with
  | Some inner ->
    let id = print_node printer ~parent ~field "RestOf" in
    print_pattern printer ~parent:id ~field:"1" inner
  | None -> print_leaf printer ~parent ~field "NoRest"

(* An index's lines, as print_call's. *)
and print_index printer ~parent ~field ~kind ~receiver ~index ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" receiver
    ((fun () ->
       print_expression printer ~parent:id ~field:"2" index;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

(* A member's lines, as print_call's. *)
and print_member printer ~parent ~field ~kind ~receiver ~name ~position rests =
  let id = print_node printer ~parent ~field kind in
  print_spine printer ~parent:id ~field:"1" receiver
    ((fun () ->
       print_text printer ~parent:id ~field:"2" name;
       print_place printer ~parent:id ~field:"3" position)
    :: rests)

and print_object_parts printer ~parent ~field parts =
  parts |> List.iter (fun (part : Ast.object_part) ->
      match part with
      | Field { key = property_key; value = property_value } ->
        let id = print_node printer ~parent ~field "Field" in
        let id = print_node printer ~parent:id ~field:"1" "Property" in
        print_text printer ~parent:id ~field:"key" property_key;
        print_expression printer ~parent:id ~field:"value" property_value
      | Object_spread (expression, position) -> print_spread printer ~parent ~field ~expression ~position)

and print_target printer ~parent ~field (target : Ast.target) =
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

and print_declarator printer ~parent ~field ({ pattern = declarator_pattern; init = declarator_init; position = declarator_position } : Ast.declarator) =
  let id = print_node printer ~parent ~field "Declarator" in
  print_pattern printer ~parent:id ~field:"pattern" declarator_pattern;
  (match declarator_init with
   | Some expression ->
     let id = print_node printer ~parent:id ~field:"init" "Initialized" in
     print_expression printer ~parent:id ~field:"1" expression
   | None -> print_leaf printer ~parent:id ~field:"init" "Uninitialized");
  print_place printer ~parent:id ~field:"at" declarator_position

(* The resolved tree, or the parser's fault, after the format's header. *)
let program_lines (parsed : (Resolve.resolved_program, Lexer.fault) result) =
  match parsed with
  | Ok resolved ->
    let printer = { out = Buffer.create 65536; last_node = 0 } in
    Buffer.add_string printer.out (header ^ "\n");
    print_block printer ~parent:0 ~field:"program" resolved.tree;
    Buffer.contents printer.out
  | Error fault -> header ^ "\n" ^ fault_line fault

(* The resolved tree's text, as kava's `tree` mode prints it: the core
   library's globals only. *)
let resolved_lines text = program_lines (Front_end.resolved_program text Ast.Core)
