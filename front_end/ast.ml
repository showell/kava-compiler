type assignment_operator = Set | Combine of Operators.binary_operator | Logically of Operators.logical_operator

type function_number = int

type slot = Unresolved | Local of { hops : int; index : int; binding : Binding.t } | Global of int | Undeclared

type binding = Let | Const | Self_name

type span = { start_offset : int; end_offset : int }

type result_type = Unsaid | Void_said | Typed_said of Written_type.t

type 'w source_expression = Number of float * Lexer.spelling * Source_position.t | Text of string | Template of string list * 'w source_expression list * Source_position.t list | Boolean of bool | Null | Undefined | Name of string * slot * Source_position.t | Array_lit of 'w source_element list * Source_position.t | Object_lit of 'w source_object_part list * Source_position.t | Unary of { operator : Operators.unary_operator; operand : 'w source_expression; position : Source_position.t; span : span } | Binary of { operator : Operators.binary_operator; left : 'w source_expression; right : 'w source_expression; position : Source_position.t; span : span } | Logical of Operators.logical_operator * 'w source_expression * 'w source_expression | Conditional of 'w source_expression * 'w source_expression * 'w source_expression | Written of 'w | Member of { receiver : 'w source_expression; key : string; position : Source_position.t; span : span } | Index of { receiver : 'w source_expression; key : 'w source_expression; position : Source_position.t; span : span } | Call of { callee : 'w source_expression; arguments : 'w source_argument list; position : Source_position.t; span : span } | Optional_member of { receiver : 'w source_expression; key : string; position : Source_position.t; span : span } | Optional_index of { receiver : 'w source_expression; key : 'w source_expression; position : Source_position.t; span : span } | Optional_call of { callee : 'w source_expression; arguments : 'w source_argument list; position : Source_position.t; span : span } | Chain of 'w source_expression | Function of 'w source_function_definition
and 'w source_write = Assign of { target : 'w source_target; operator : assignment_operator; value : 'w source_value; position : Source_position.t; operator_position : Source_position.t; span : span } | Update of { target : 'w source_target; step : Operators.step; position : Source_position.t; operator_position : Source_position.t; span : span } | Destructure of 'w source_pattern * 'w source_value * Source_position.t

and js = Nested of js source_write [@@unboxed]

and 'w source_argument = Single of 'w source_expression | Spread of 'w source_expression * Source_position.t | Handed_argument of 'w source_expression | Inout_argument of 'w source_expression | Lent_argument of { place : 'w source_expression; at : Source_position.t }

and 'w source_element = Single of 'w source_expression | Spread of 'w source_expression * Source_position.t

and ('w, 'name) source_function_shape = { name : 'name; parameters : 'w source_parameters; result : result_type; cost : 'w source_claim option; contract : 'w source_contract_clause list; locals : string list; base : Binding.t; statements : 'w source_statement list; captures : bool; position : Source_position.t; number : function_number }

and 'w source_function_definition = ('w, string option) source_function_shape

and 'w source_declared_function = ('w, string) source_function_shape

and 'w source_parameters = { each : 'w source_parameter list; rest : 'w source_rest option }

and 'w source_parameter =
  | Named_parameter of { name : string; slot : slot; position : Source_position.t; hold : parameter_hold option; written : Written_type.t option; default : 'w source_value option }
  | Destructured_parameter of { pattern : 'w source_pattern; owned : bool; written : Written_type.t option; default : 'w source_value option }

and 'w source_rest = Named_rest of { name : string; slot : slot; position : Source_position.t; hold : parameter_hold option; written : Written_type.t option } | Destructured_rest of { pattern : 'w source_pattern; owned : bool; written : Written_type.t option }

and parameter_hold = Own | Lent | Inout

and sized_class = Logarithmic | Linear | Linearithmic | Quadratic | Cubic

and 'w source_claim = { over : 'w source_claim_over; position : Source_position.t }

and 'w source_claim_over = Constant | Over of { sized_class : sized_class; size : 'w source_expression }

and parameter_name = { name : string; position : Source_position.t }

and 'w source_parameter_binding = Plain | Patterned of { items : 'w source_defaulted_pattern list; rest : 'w source_pattern option }

and 'w source_defaulted_pattern = { pattern : 'w source_pattern; default : 'w source_value option }

and 'w source_value = Plain_value of 'w source_expression | Handed_value of 'w source_expression

and 'w source_pattern = Leaf of 'w source_target | Array_pattern of 'w source_array_item list * 'w source_pattern option | Object_pattern of 'w source_property_pattern list * 'w source_pattern option

and 'w source_array_item = Hole | Item of 'w source_defaulted_pattern

and 'w source_property_pattern = { key : string; value : 'w source_defaulted_pattern }

and 'w source_target = To_name of string * slot * Source_position.t | To_member of 'w source_expression * string | To_index of { receiver : 'w source_expression; key : 'w source_expression; position : Source_position.t; span : span }

and 'w source_statement = Expression of 'w source_expression | Effect of 'w source_write | Declare of binding * 'w source_declarator list | Declare_owned of 'w source_owned_declaration | Function_declaration of 'w source_function_declaration | If of 'w source_expression * 'w source_statement * 'w source_statement | While of 'w source_while_loop | For of 'w source_for_loop | For_of of 'w source_for_of_loop | Block_statement of 'w source_block | Return of 'w source_expression | Switch of 'w source_switch_statement | Break of label option | Continue of label option | Labelled of label * 'w source_statement | Empty

and 'w source_loop_update = Stepped_by of 'w source_write | Evaluated of 'w source_expression

and 'w source_function_declaration = { definition : 'w source_declared_function; slot : slot }

and label = int

and scope = { names : string list; base : Binding.t }

and 'w source_block = { statements : 'w source_statement list; scope : scope option; captures : bool }

and 'w source_owned_declaration = { binding : binding; name : string; slot : slot; position : Source_position.t; written : Written_type.t option; value : 'w source_value option }

and 'w source_declarator = { pattern : 'w source_pattern; written : Written_type.t option; init : 'w source_value option; position : Source_position.t }

and 'w source_for_loop = { labels : int list; names : string list; base : Binding.t; init : 'w source_statement; test : 'w source_expression option; update : 'w source_loop_update option; clauses : 'w source_loop_clauses; body : 'w source_statement; captures : bool }

and 'w source_for_of_loop = { labels : int list; binding : binding; pattern : 'w source_pattern; written : Written_type.t option; names : string list; base : Binding.t; iterable : 'w source_expression; clauses : 'w source_loop_clauses; body : 'w source_statement; captures : bool; position : Source_position.t }

and 'w source_switch_statement = { discriminant : 'w source_expression; cases : 'w source_case list; scope : scope option; captures : bool }

and 'w source_case = { test : 'w source_expression option; statements : 'w source_statement list }

and 'w source_while_loop = { test : 'w source_expression; body : 'w source_statement; order : 'w source_test_placement; labels : int list }

and 'w source_test_placement = Test_first of 'w source_loop_clauses | Test_after

and 'w source_loop_clauses = { cost : 'w source_claim option; invariants : 'w source_invariant list }

and 'w source_invariant = { condition : 'w source_expression; position : Source_position.t }

and contract_word = Requires | Ensures

and 'w source_contract_clause = { word : contract_word; condition : 'w source_expression; position : Source_position.t }

and 'w source_object_part = Field of 'w source_property | Object_spread of 'w source_expression * Source_position.t

and 'w source_property = { key : string; value : 'w source_expression }

type 'w source_item =
  | Statement of 'w source_statement
  | Expect of { condition : 'w source_expression; position : Source_position.t; span : span }
  | Type_alias of { name : string; body : Written_type.alias_body; position : Source_position.t }

type 'w source_written_program = { items : 'w source_item list; scope : scope option; captures : bool }

let program_statements (program : 'w source_written_program) : 'w source_statement list =
  List.filter_map (function Statement statement -> Some statement | Expect { condition; _ } -> Some (Expression condition) | Type_alias _ -> None) program.items

let statements_without_expects (program : 'w source_written_program) : 'w source_statement list =
  List.filter_map (function Statement statement -> Some statement | Expect _ | Type_alias _ -> None) program.items

let as_block (program : 'w source_written_program) : 'w source_block = { statements = program_statements program; scope = program.scope; captures = program.captures }

let block_without_expects (program : 'w source_written_program) : 'w source_block =
  { statements = statements_without_expects program; scope = program.scope; captures = program.captures }

type kava = |

type expression = kava source_expression
type write = kava source_write
type element = kava source_element
type argument = kava source_argument
type 'name function_shape = (kava, 'name) source_function_shape
type function_definition = kava source_function_definition
type declared_function = kava source_declared_function
type parameters = kava source_parameters
type parameter = kava source_parameter
type rest = kava source_rest
type parameter_binding = kava source_parameter_binding
type defaulted_pattern = kava source_defaulted_pattern
type pattern = kava source_pattern
type array_item = kava source_array_item
type property_pattern = kava source_property_pattern
type target = kava source_target
type statement = kava source_statement
type loop_update = kava source_loop_update
type function_declaration = kava source_function_declaration
type block = kava source_block
type declarator = kava source_declarator
type value = kava source_value

type claim = kava source_claim
type loop_clauses = kava source_loop_clauses
type invariant = kava source_invariant
type contract_clause = kava source_contract_clause
type test_placement = kava source_test_placement
type owned_declaration = kava source_owned_declaration
type for_loop = kava source_for_loop
type for_of_loop = kava source_for_of_loop
type switch_statement = kava source_switch_statement
type case = kava source_case
type while_loop = kava source_while_loop
type object_part = kava source_object_part
type property = kava source_property
type item = kava source_item
type written_program = kava source_written_program

type js_expression = js source_expression
type js_write = js source_write
type js_element = js source_element
type js_argument = js source_argument
type 'name js_function_shape = (js, 'name) source_function_shape
type js_function_definition = js source_function_definition
type js_declared_function = js source_declared_function
type js_parameters = js source_parameters
type js_parameter = js source_parameter
type js_rest = js source_rest
type js_parameter_binding = js source_parameter_binding
type js_defaulted_pattern = js source_defaulted_pattern
type js_pattern = js source_pattern
type js_array_item = js source_array_item
type js_property_pattern = js source_property_pattern
type js_target = js source_target
type js_statement = js source_statement
type js_loop_update = js source_loop_update
type js_function_declaration = js source_function_declaration
type js_block = js source_block
type js_declarator = js source_declarator
type js_value = js source_value

type js_claim = js source_claim
type js_loop_clauses = js source_loop_clauses
type js_invariant = js source_invariant
type js_contract_clause = js source_contract_clause
type js_test_placement = js source_test_placement
type js_owned_declaration = js source_owned_declaration
type js_for_loop = js source_for_loop
type js_for_of_loop = js source_for_of_loop
type js_switch_statement = js source_switch_statement
type js_case = js source_case
type js_while_loop = js source_while_loop
type js_object_part = js source_object_part
type js_property = js source_property
type js_item = js source_item
type js_written_program = js source_written_program

let parsed_scope names : scope = { names; base = Binding.unminted }

type library = Core | Canvas

type program = block

type js_program = js_block

let js_statement_made (e : js_expression) : js_statement = match e with Written (Nested w) -> Effect w | e -> Expression e

let js_update_expression (u : js_loop_update) : js_expression = match u with Stepped_by w -> Written (Nested w) | Evaluated e -> e

let js_update_made (e : js_expression) : js_loop_update = match e with Written (Nested w) -> Stepped_by w | e -> Evaluated e

let argument_element (argument : 'w source_argument) : 'w source_element =
  match argument with
  | Single expression | Handed_argument expression | Inout_argument expression | Lent_argument { place = expression; _ } -> Single expression
  | Spread (expression, at) -> Spread (expression, at)

let argument_elements (arguments : 'w source_argument list) : 'w source_element list = Long_lists.map argument_element arguments

let argument_expression (argument : 'w source_argument) : 'w source_expression =
  match argument with Single expression | Spread (expression, _) | Handed_argument expression | Inout_argument expression | Lent_argument { place = expression; _ } -> expression

let value_expression (value : 'w source_value) : 'w source_expression = match value with Plain_value expression | Handed_value expression -> expression

let owned_declarator (owned : 'w source_owned_declaration) : 'w source_declarator =
  { pattern = Leaf (To_name (owned.name, owned.slot, owned.position)); written = owned.written; init = owned.value; position = owned.position }

let declared_view (owned : 'w source_owned_declaration) : 'w source_statement = Declare (owned.binding, [ owned_declarator owned ])

let declarators (statement : 'w source_statement) : 'w source_declarator list =
  match statement with Declare (_, declared) -> declared | Declare_owned owned -> [ owned_declarator owned ] | _ -> []

let hold_spelling (hold : parameter_hold) : string = match hold with Own -> "own" | Lent -> "lent" | Inout -> "inout"

type claim_class = Constant_class | Sized of sized_class

let claim_class_named (word : string) : claim_class option =
  match word with
  | "constant" -> Some Constant_class
  | "logarithmic" -> Some (Sized Logarithmic)
  | "linear" -> Some (Sized Linear)
  | "linearithmic" -> Some (Sized Linearithmic)
  | "quadratic" -> Some (Sized Quadratic)
  | "cubic" -> Some (Sized Cubic)
  | _ -> None

let in_source_order (placed : (int * 'a) list) : 'a list = Long_lists.map snd (List.stable_sort (fun (a, _) (b, _) -> compare a b) placed)

let sized_at (cost : 'w source_claim option) : (int * 'w source_expression) list = match cost with Some { over = Over { size; _ }; position } -> [ (position.offset, size) ] | Some { over = Constant; _ } | None -> []

let head_expressions (shape : ('w, 'name) source_function_shape) : 'w source_expression list =
  in_source_order (Long_lists.append (sized_at shape.cost) (Long_lists.map (fun (each : 'w source_contract_clause) -> (each.position.offset, each.condition)) shape.contract))

let contract_word_spelling (word : contract_word) : string = match word with Requires -> "requires" | Ensures -> "ensures"

let loop_clause_expressions (clauses : 'w source_loop_clauses) : 'w source_expression list =
  in_source_order (Long_lists.append (sized_at clauses.cost) (Long_lists.map (fun (each : 'w source_invariant) -> (each.position.offset, each.condition)) clauses.invariants))

let test_first_clauses (order : 'w source_test_placement) : 'w source_expression list = match order with Test_first clauses -> loop_clause_expressions clauses | Test_after -> []

let sized_class_spelling (sized_class : sized_class) : string =
  match sized_class with Logarithmic -> "logarithmic" | Linear -> "linear" | Linearithmic -> "linearithmic" | Quadratic -> "quadratic" | Cubic -> "cubic"

let pattern_bindings (pattern : 'w source_pattern) : parameter_name list =
  let rec add names (pattern : 'w source_pattern) =
    match pattern with
    | Leaf (To_name (name, _, position)) -> ({ name; position } : parameter_name) :: names
    | Leaf (To_member _ | To_index _) -> names
    | Array_pattern (items, rest) ->
      add_rest (List.fold_left (fun names item -> match item with Item { pattern = inner; _ } -> add names inner | Hole -> names) names items) rest
    | Object_pattern (properties, rest) ->
      add_rest (List.fold_left (fun names (property : 'w source_property_pattern) -> add names property.value.pattern) names properties) rest
  and add_rest names rest = match rest with Some inner -> add names inner | None -> names in
  (List.rev (add [] pattern))

let pattern_names (pattern : 'w source_pattern) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) (pattern_bindings pattern)

let parameter_bindings (parameters : 'w source_parameters) : parameter_name list =
  let each_bound (parameter : 'w source_parameter) =
    match parameter with
    | Named_parameter { name; position; _ } -> [ ({ name; position } : parameter_name) ]
    | Destructured_parameter { pattern; _ } -> pattern_bindings pattern
  in
  let rest_bound = match parameters.rest with Some (Named_rest { name; position; _ }) -> [ ({ name; position } : parameter_name) ] | Some (Destructured_rest { pattern; _ }) -> pattern_bindings pattern | None -> [] in
  Long_lists.append (Long_lists.concat_map each_bound parameters.each) rest_bound

let parameter_binding (parameters : 'w source_parameters) : 'w source_parameter_binding =
  let is_bare (parameter : 'w source_parameter) : bool = match parameter with Named_parameter { default = None; _ } -> true | Named_parameter _ | Destructured_parameter _ -> false in
  if parameters.rest = None && List.for_all is_bare parameters.each then Plain
  else
    let item (parameter : 'w source_parameter) : 'w source_defaulted_pattern =
      match parameter with
      | Named_parameter { name; slot; position; default; _ } -> { pattern = Leaf (To_name (name, slot, position)); default }
      | Destructured_parameter { pattern; default; _ } -> { pattern; default }
    in
    let rest = match parameters.rest with Some (Named_rest { name; slot; position; _ }) -> Some (Leaf (To_name (name, slot, position))) | Some (Destructured_rest { pattern; _ }) -> Some pattern | None -> None in
    Patterned { items = Long_lists.map item parameters.each; rest }

let parameter_names (parameters : 'w source_parameters) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) (parameter_bindings parameters)

type math_function = Floor | Ceil | Round | Trunc | Abs | Sign | Sqrt | Min | Max | Fround | Imul

let math_functions = [ Floor; Ceil; Round; Trunc; Abs; Sign; Sqrt; Min; Max; Fround; Imul ]

let math_function_key (f : math_function) : string =
  match f with
  | Floor -> "floor"
  | Ceil -> "ceil"
  | Round -> "round"
  | Trunc -> "trunc"
  | Abs -> "abs"
  | Sign -> "sign"
  | Sqrt -> "sqrt"
  | Min -> "min"
  | Max -> "max"
  | Fround -> "fround"
  | Imul -> "imul"

let math_keys = Long_lists.append (Long_lists.map math_function_key math_functions) [ "PI"; "E" ]

let math_name key = "math_" ^ String.lowercase_ascii key

let global_names (library : library) : string list =
  let core =
    [ "console"; "Math"; "Object"; "String"; "Array"; "Number"; "NaN"; "Infinity"; "setTimeout"; "setInterval"; "clearTimeout"; "clearInterval";
      "print_line"; "string_from_char_code"; "range" ]
  in
  let canvas =
    [ "background"; "fill"; "noFill"; "stroke"; "noStroke"; "line"; "rect"; "circle"; "ellipse"; "polygon"; "text"; "forward"; "back"; "turn";
      "penUp"; "penDown"; "goto"; "mouseX"; "mouseY"; "keyIsDown"; "onClick"; "onCollect" ]
  in
  let math = Long_lists.map math_name math_keys in
  match library with Core -> Long_lists.append core math | Canvas -> Long_lists.append core (Long_lists.append canvas math)

let is_print_line (callee : 'w source_expression) : bool = match callee with Name ("print_line", Global _, _) -> true | _ -> false

let children (e : expression) : expression list =
  let elements (items : element list) = Long_lists.map (fun (item : element) -> match item with Single x | Spread (x, _) -> x) items in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ | Function _ -> []
  | Template (_, xs, _) -> xs
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> Long_lists.map (function Field { value; _ } -> value | Object_spread (x, _) -> x) parts
  | Unary { operand; _ } -> [ operand ]
  | Binary { left; right; _ } | Logical (_, left, right) -> [ left; right ]
  | Conditional (a, b, c) -> [ a; b; c ]
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: Long_lists.map argument_expression arguments
  | Chain x -> [ x ]
  | Written _ -> .

let js_exceptions =
  let table = Hashtbl.create 16 in
  List.iter (fun key -> Hashtbl.replace table (math_name key) ("Math." ^ key)) math_keys;
  Hashtbl.replace table "is_nan" "isNaN";
  Hashtbl.replace table "string_from_char_code" "String.fromCharCode";
  table

let js_spelling (name : string) : string =
  match Hashtbl.find_opt js_exceptions name with
  | Some js -> js
  | None -> (
    match String.split_on_char '_' name with
    | [] -> name
    | first :: rest -> String.concat "" (first :: Long_lists.map String.capitalize_ascii rest))
