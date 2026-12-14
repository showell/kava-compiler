(* SCAFFOLDING: deleted, with roc_shaped_parser.ml, generated/roc_shaped_ast.ml
   and port/module_names.txt, when the middle layers cut over to the hand
   Ast (docs/MIDDLE.md, "The Roc-shaped tree").

   Written by hand: the hand front end's tree (front_end/ast.ml) in the shape
   Roc's Ast has (Roc_shaped_ast, which the transpiler generates from
   js/roc/Ast.roc beside the hand Ast: port/module_names.txt), so the
   transpiled middle reads exactly the shapes the Roc reads, and the
   transpiler learns no reshaping rule (docs/MIDDLE.md, "The Roc-shaped
   tree"). One pass, constructor for constructor; scaffolding, deleted
   with the middle's cutover.

   Where the two differ, the hand Ast's reshaping undone: its lists are
   Rlists; its options are the Roc's own two-tag unions (a rest, a
   default, an initializer, a for loop's test and update, a scope, a
   label), but where the run makes the Roc's union an option too (a
   catch's binding, a finally block, a case's test); its
   bools are the Roc's Capture; its records hold the Roc's fields (a
   function's parameters' names and binding flat, a defaulted pattern's
   two fields flat in each holder); an anonymous function's name is the
   Roc's empty text; a declared function is a definition beside its slot.
   A change of the run's options (which unions are options) fails this
   module's build, never its output. *)

open Roc
module R = Roc_shaped_ast

let rlist f items = Rlist.of_list (List.map f items)

let binary_operator : Ast.binary_operator -> R.binary_operator = function
  | Add -> Add
  | Subtract -> Subtract
  | Multiply -> Multiply
  | Divide -> Divide
  | Remainder -> Remainder
  | Power -> Power
  | Strict_equal -> Strict_equal
  | Strict_not_equal -> Strict_not_equal
  | Less -> Less
  | Less_or_equal -> Less_or_equal
  | Greater -> Greater
  | Greater_or_equal -> Greater_or_equal
  | Bit_and -> Bit_and
  | Bit_or -> Bit_or
  | Bit_exclusive_or -> Bit_exclusive_or
  | Shift_left -> Shift_left
  | Shift_right -> Shift_right
  | Shift_right_unsigned -> Shift_right_unsigned

let logical_operator : Ast.logical_operator -> R.logical_operator = function And -> And | Or -> Or | Nullish -> Nullish

let assignment_operator : Ast.assignment_operator -> R.assignment_operator = function
  | Set -> Set
  | Combine operator -> Combine (binary_operator operator)
  | Logically operator -> Logically (logical_operator operator)

let unary_operator : Ast.unary_operator -> R.unary_operator = function
  | Not -> Not
  | Negate -> Negate
  | Plus -> Plus
  | Type_of -> Type_of
  | Bit_not -> Bit_not

let fixity : Ast.fixity -> R.fixity = function Prefix -> Prefix | Postfix -> Postfix
let step : Ast.step -> R.step = function Increment -> Increment | Decrement -> Decrement
let form : Ast.form -> R.form = function Ordinary -> Ordinary | Makes_instances -> Makes_instances | Method -> Method
let binding : Ast.binding -> R.binding = function Let -> Let | Const -> Const | Self_name -> Self_name
let test_placement : Ast.test_placement -> R.test_placement = function Test_first -> Test_first | Test_after -> Test_after

let slot : Ast.slot -> R.slot = function
  | Unresolved -> Unresolved
  | Local { hops; index } -> Local { hops; index }
  | Global index -> Global index
  | Undeclared -> Undeclared

let capture captures : R.capture = if captures then Captures else Captures_nothing
let scoping (scope : Rstr.t list option) : R.scoping = match scope with Some names -> Scoped (Rlist.of_list names) | None -> Unscoped
let label (label : Ast.label option) : R.label = match label with Some number -> Named number | None -> Unlabelled

let rec expression (e : Ast.expression) : R.expression =
  match e with
  | Number (value, spelling) -> Number (value, spelling)
  | Text text -> Text text
  | Template (texts, values, places) -> Template (Rlist.of_list texts, rlist expression values, Rlist.of_list places)
  | Boolean b -> Boolean b
  | Null -> Null
  | Undefined -> Undefined
  | Name (name, s, position) -> Name (name, slot s, position)
  | Array_lit (elements, position) -> Array_lit (rlist element elements, position)
  | Object_lit parts -> Object_lit (rlist object_part parts)
  | Unary (operator, operand, position) -> Unary (unary_operator operator, expression operand, position)
  | Binary (operator, left, right, position) -> Binary (binary_operator operator, expression left, expression right, position)
  | Logical (operator, left, right) -> Logical (logical_operator operator, expression left, expression right)
  | Conditional (test, yes, no) -> Conditional (expression test, expression yes, expression no)
  | Assign { target = t; operator; value; position; operator_position = _ } -> Assign (target t, assignment_operator operator, expression value, position)
  | Update { target = t; step = s; fixity = f; position; operator_position = _ } -> Update (target t, step s, fixity f, position)
  | Member (receiver, name, position) -> Member (expression receiver, name, position)
  | Index (receiver, index, position) -> Index (expression receiver, expression index, position)
  | Call (callee, arguments, position) -> Call (expression callee, rlist element arguments, position)
  | Optional_member (receiver, name, position) -> Optional_member (expression receiver, name, position)
  | Optional_index (receiver, index, position) -> Optional_index (expression receiver, expression index, position)
  | Optional_call (callee, arguments, position) -> Optional_call (expression callee, rlist element arguments, position)
  | Chain inner -> Chain (expression inner)
  | Function definition -> Function (function_definition ~name:(Option.value definition.name ~default:"") definition)
  | Destructure (p, value, position) -> Destructure (pattern p, expression value, position)
  | New (callee, arguments, position) -> New (expression callee, rlist element arguments, position)
  | Instance (names, value) -> Instance (Rlist.of_list names, expression value)
  | Instance_of (value, class_value, name, position) -> Instance_of (expression value, expression class_value, name, position)

and element (e : Ast.element) : R.element =
  match e with Single value -> Single (expression value) | Spread (value, position) -> Spread (expression value, position)

and object_part (part : Ast.object_part) : R.object_part =
  match part with
  | Field { key; value } -> Field { property_key = key; property_value = expression value }
  | Object_spread (value, position) -> Object_spread (expression value, position)

(* A function, its name given apart: the hand Ast's is an option in an
   expression and required in a declaration; the Roc's is text, empty for
   an anonymous function. *)
and function_definition : 'name. name:Rstr.t -> 'name Ast.function_shape -> R.function_definition =
 fun ~name f ->
  {
    function_name = name;
    function_parameters = Rlist.of_list f.parameters.names;
    function_binding = parameter_binding f.parameters.binding;
    function_names = Rlist.of_list f.locals;
    function_statements = rlist statement f.statements;
    function_capture = capture f.captures;
    function_form = form f.form;
    function_position = f.position;
  }

and parameter_binding (b : Ast.parameter_binding) : R.parameter_binding =
  match b with
  | Plain -> Plain
  | Patterned { items; rest = r } ->
    Patterned { items = rlist (fun (item : Ast.defaulted_pattern) -> { R.parameter_pattern = pattern item.pattern; parameter_default = default item.default }) items; rest = rest r }

and default (d : Ast.expression option) : R.default = match d with Some value -> Defaulted (expression value) | None -> No_default
and rest (r : Ast.pattern option) : R.rest = match r with Some inner -> Rest_of (pattern inner) | None -> No_rest

and pattern (p : Ast.pattern) : R.pattern =
  match p with
  | Leaf t -> Leaf (target t)
  | Array_pattern (items, r) -> Array_pattern (rlist array_item items, rest r)
  | Object_pattern (properties, r) -> Object_pattern (rlist property_pattern properties, rest r)

and array_item (item : Ast.array_item) : R.array_item =
  match item with Hole -> Hole | Item { pattern = inner; default = d } -> Item (pattern inner, default d)

and property_pattern (property : Ast.property_pattern) : R.property_pattern =
  { property_pattern_key = property.key; property_pattern_pattern = pattern property.value.pattern; property_pattern_default = default property.value.default }

and target (t : Ast.target) : R.target =
  match t with
  | To_name (name, s, position) -> To_name (name, slot s, position)
  | To_member (receiver, name) -> To_member (expression receiver, name)
  | To_index (receiver, index) -> To_index (expression receiver, expression index)

and statement (s : Ast.statement) : R.statement =
  match s with
  | Expression value -> Expression (expression value)
  | Declare (b, declarators) -> Declare (binding b, rlist declarator declarators)
  | Function_declaration { definition; slot = s } -> Function_declaration (function_definition ~name:definition.name definition, slot s)
  | If (test, yes, no) -> If (expression test, statement yes, statement no)
  | While loop ->
    While { while_test = expression loop.test; while_body = statement loop.body; while_order = test_placement loop.order; while_labels = Rlist.of_list loop.labels }
  | For loop ->
    For
      {
        for_labels = Rlist.of_list loop.labels;
        for_names = Rlist.of_list loop.names;
        for_init = statement loop.init;
        for_test = (match loop.test with Some test -> Tested (expression test) | None -> Always);
        for_update = (match loop.update with Some update -> Updated (expression update) | None -> No_update);
        for_body = statement loop.body;
        for_capture = capture loop.captures;
      }
  | For_of loop ->
    For_of
      {
        for_of_labels = Rlist.of_list loop.labels;
        for_of_binding = binding loop.binding;
        for_of_pattern = pattern loop.pattern;
        for_of_names = Rlist.of_list loop.names;
        for_of_iterable = expression loop.iterable;
        for_of_body = statement loop.body;
        for_of_capture = capture loop.captures;
        for_of_position = loop.position;
      }
  | Block_statement b -> Block_statement (block b)
  | Return value -> Return (expression value)
  | Throw (value, position) -> Throw (expression value, position)
  | Try t -> Try { block = block t.block; handler = (match t.handler with Some c -> Caught (catch_clause c) | None -> Uncaught); finalizer = Option.map block t.finalizer }
  | Switch switch ->
    Switch
      {
        switch_discriminant = expression switch.discriminant;
        switch_cases = rlist (fun (c : Ast.case) -> { R.case_test = Option.map expression c.test; case_statements = rlist statement c.statements }) switch.cases;
        switch_scope = scoping switch.scope;
        switch_capture = capture switch.captures;
      }
  | Break l -> Break (label l)
  | Continue l -> Continue (label l)
  | Labelled (number, body) -> Labelled (number, statement body)
  | Empty -> Empty

and catch_clause (c : Ast.catch_clause) : R.catch_clause =
  { catch_parameter = Option.map pattern c.parameter; catch_names = Rlist.of_list c.names; catch_body = block c.body; catch_capture = capture c.captures; catch_position = c.position }

and declarator (d : Ast.declarator) : R.declarator =
  { declarator_pattern = pattern d.pattern; declarator_init = (match d.init with Some value -> Initialized (expression value) | None -> Uninitialized); declarator_position = d.position }

and block (b : Ast.block) : R.block = { block_statements = rlist statement b.statements; block_scope = scoping b.scope; block_capture = capture b.captures }

(* The program, as Roc's Parser.program_of gives it. *)
let program (tree : Ast.program) : R.program = block tree

(* The Roc-shaped library as the hand front end takes it. *)
let hand_library (library : R.library) : Ast.library = match library with Core -> Core | Canvas -> Canvas
