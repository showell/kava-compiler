type binary_operator = Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type logical_operator = And | Or | Nullish

type assignment_operator = Set | Combine of binary_operator | Logically of logical_operator

type form = Ordinary | Makes_instances | Method

type function_number = int

type slot = Unresolved | Local of { hops : int; index : int; binding : Binding.t } | Global of int | Undeclared

type binding = Let | Const | Self_name

type test_placement = Test_first | Test_after

type step = Increment | Decrement

type unary_operator = Not | Negate | Plus | Type_of | Bit_not

type span = { start_offset : int; end_offset : int }

type 'w source_expression = Number of float * Lexer.spelling * Lexer.source_position | Text of string | Template of string list * 'w source_expression list * Lexer.source_position list | Boolean of bool | Null | Undefined | Name of string * slot * Lexer.source_position | Array_lit of 'w source_element list * Lexer.source_position | Object_lit of 'w source_object_part list * Lexer.source_position | Unary of { operator : unary_operator; operand : 'w source_expression; position : Lexer.source_position; span : span } | Binary of { operator : binary_operator; left : 'w source_expression; right : 'w source_expression; position : Lexer.source_position; span : span } | Logical of logical_operator * 'w source_expression * 'w source_expression | Conditional of 'w source_expression * 'w source_expression * 'w source_expression | Written of 'w | Member of { receiver : 'w source_expression; key : string; position : Lexer.source_position; span : span } | Index of { receiver : 'w source_expression; key : 'w source_expression; position : Lexer.source_position; span : span } | Call of { callee : 'w source_expression; arguments : 'w source_element list; position : Lexer.source_position; span : span } | Optional_member of { receiver : 'w source_expression; key : string; position : Lexer.source_position; span : span } | Optional_index of { receiver : 'w source_expression; key : 'w source_expression; position : Lexer.source_position; span : span } | Optional_call of { callee : 'w source_expression; arguments : 'w source_element list; position : Lexer.source_position; span : span } | Chain of 'w source_expression | Function of 'w source_function_definition | New of 'w source_expression * 'w source_element list * Lexer.source_position | Instance of string list * 'w source_expression | Instance_of of 'w source_expression * 'w source_expression * string * Lexer.source_position

and 'w source_write = Assign of { target : 'w source_target; operator : assignment_operator; value : 'w source_expression; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Update of { target : 'w source_target; step : step; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Destructure of 'w source_pattern * 'w source_expression * Lexer.source_position

and js = Nested of js source_write [@@unboxed]

and 'w source_element = Single of 'w source_expression | Spread of 'w source_expression * Lexer.source_position

and ('w, 'name) source_function_shape = { name : 'name; parameters : 'w source_parameters; locals : string list; base : Binding.t; statements : 'w source_statement list; captures : bool; form : form; position : Lexer.source_position; number : function_number }

and 'w source_function_definition = ('w, string option) source_function_shape

and 'w source_declared_function = ('w, string) source_function_shape

and 'w source_parameters = { names : parameter_name list; binding : 'w source_parameter_binding }

and parameter_name = { name : string; position : Lexer.source_position }

and 'w source_parameter_binding = Plain | Patterned of { items : 'w source_defaulted_pattern list; rest : 'w source_pattern option }

and 'w source_defaulted_pattern = { pattern : 'w source_pattern; default : 'w source_expression option }

and 'w source_pattern = Leaf of 'w source_target | Array_pattern of 'w source_array_item list * 'w source_pattern option | Object_pattern of 'w source_property_pattern list * 'w source_pattern option

and 'w source_array_item = Hole | Item of 'w source_defaulted_pattern

and 'w source_property_pattern = { key : string; value : 'w source_defaulted_pattern }

and 'w source_target = To_name of string * slot * Lexer.source_position | To_member of 'w source_expression * string | To_index of { receiver : 'w source_expression; key : 'w source_expression; position : Lexer.source_position; span : span }

and 'w source_statement = Expression of 'w source_expression | Effect of 'w source_write | Declare of binding * 'w source_declarator list | Function_declaration of 'w source_function_declaration | If of 'w source_expression * 'w source_statement * 'w source_statement | While of 'w source_while_loop | For of 'w source_for_loop | For_of of 'w source_for_of_loop | Block_statement of 'w source_block | Return of 'w source_expression | Throw of 'w source_expression * Lexer.source_position | Try of 'w source_try_statement | Switch of 'w source_switch_statement | Break of label option | Continue of label option | Labelled of label * 'w source_statement | Empty

and 'w source_loop_update = Stepped_by of 'w source_write | Evaluated of 'w source_expression

and 'w source_function_declaration = { definition : 'w source_declared_function; slot : slot }

and label = int

and scope = { names : string list; base : Binding.t }

and 'w source_block = { statements : 'w source_statement list; scope : scope option; captures : bool }

and 'w source_declarator = { pattern : 'w source_pattern; init : 'w source_expression option; position : Lexer.source_position }

and 'w source_for_loop = { labels : int list; names : string list; base : Binding.t; init : 'w source_statement; test : 'w source_expression option; update : 'w source_loop_update option; body : 'w source_statement; captures : bool }

and 'w source_for_of_loop = { labels : int list; binding : binding; pattern : 'w source_pattern; names : string list; base : Binding.t; iterable : 'w source_expression; body : 'w source_statement; captures : bool; position : Lexer.source_position }

and 'w source_switch_statement = { discriminant : 'w source_expression; cases : 'w source_case list; scope : scope option; captures : bool }

and 'w source_case = { test : 'w source_expression option; statements : 'w source_statement list }

and 'w source_try_statement = { block : 'w source_block; handler : 'w source_catch_clause option; finalizer : 'w source_block option }

and 'w source_catch_clause = { bound : ('w source_pattern * scope) option; body : 'w source_block; captures : bool; position : Lexer.source_position }

and 'w source_while_loop = { test : 'w source_expression; body : 'w source_statement; order : test_placement; labels : int list }

and 'w source_object_part = Field of 'w source_property | Object_spread of 'w source_expression * Lexer.source_position

and 'w source_property = { key : string; value : 'w source_expression }

type kava = |

type expression = kava source_expression
type write = kava source_write
type element = kava source_element
type 'name function_shape = (kava, 'name) source_function_shape
type function_definition = kava source_function_definition
type declared_function = kava source_declared_function
type parameters = kava source_parameters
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
type for_loop = kava source_for_loop
type for_of_loop = kava source_for_of_loop
type switch_statement = kava source_switch_statement
type case = kava source_case
type try_statement = kava source_try_statement
type catch_clause = kava source_catch_clause
type while_loop = kava source_while_loop
type object_part = kava source_object_part
type property = kava source_property

type js_expression = js source_expression
type js_write = js source_write
type js_element = js source_element
type 'name js_function_shape = (js, 'name) source_function_shape
type js_function_definition = js source_function_definition
type js_declared_function = js source_declared_function
type js_parameters = js source_parameters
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
type js_for_loop = js source_for_loop
type js_for_of_loop = js source_for_of_loop
type js_switch_statement = js source_switch_statement
type js_case = js source_case
type js_try_statement = js source_try_statement
type js_catch_clause = js source_catch_clause
type js_while_loop = js source_while_loop
type js_object_part = js source_object_part
type js_property = js source_property

let parsed_scope names : scope = { names; base = Binding.unminted }

type library = Core | Canvas

type program = block

type js_program = js_block

let js_statement_made (e : js_expression) : js_statement = match e with Written (Nested w) -> Effect w | e -> Expression e

let js_update_expression (u : js_loop_update) : js_expression = match u with Stepped_by w -> Written (Nested w) | Evaluated e -> e

let js_update_made (e : js_expression) : js_loop_update = match e with Written (Nested w) -> Stepped_by w | e -> Evaluated e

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

let parameter_names (parameters : 'w source_parameters) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) parameters.names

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
      "Error"; "TypeError"; "RangeError"; "ReferenceError"; "SyntaxError"; "Map"; "Set"; "print_line"; "string_from_char_code"; "range" ]
  in
  let canvas =
    [ "background"; "fill"; "noFill"; "stroke"; "noStroke"; "line"; "rect"; "circle"; "ellipse"; "polygon"; "text"; "forward"; "back"; "turn";
      "penUp"; "penDown"; "goto"; "mouseX"; "mouseY"; "keyIsDown"; "onClick"; "onCollect" ]
  in
  let math = Long_lists.map math_name math_keys in
  match library with Core -> Long_lists.append core math | Canvas -> Long_lists.append core (Long_lists.append canvas math)

let is_print_line (callee : 'w source_expression) : bool = match callee with Name ("print_line", Global _, _) -> true | _ -> false

let children (e : expression) : expression list =
  let elements items = Long_lists.map (function Single x | Spread (x, _) -> x) items in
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
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | New (callee, arguments, _) -> callee :: elements arguments
  | Chain x | Instance (_, x) -> [ x ]
  | Instance_of (a, b, _, _) -> [ a; b ]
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
