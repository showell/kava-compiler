type binary_operator = Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type logical_operator = And | Or | Nullish

type assignment_operator = Set | Combine of binary_operator | Logically of logical_operator

type fixity = Prefix | Postfix

type form = Ordinary | Makes_instances | Method

type function_number = int

type slot = Unresolved | Local of { hops : int; index : int; binding : Binding.t } | Global of int | Undeclared

type binding = Let | Const | Self_name

type test_placement = Test_first | Test_after

type step = Increment | Decrement

type unary_operator = Not | Negate | Plus | Type_of | Bit_not

type span = { start_offset : int; end_offset : int }

type expression = Number of float * Lexer.spelling * Lexer.source_position | Text of string | Template of string list * expression list * Lexer.source_position list | Boolean of bool | Null | Undefined | Name of string * slot * Lexer.source_position | Array_lit of element list * Lexer.source_position | Object_lit of object_part list * Lexer.source_position | Unary of { operator : unary_operator; operand : expression; position : Lexer.source_position; span : span } | Binary of { operator : binary_operator; left : expression; right : expression; position : Lexer.source_position; span : span } | Logical of logical_operator * expression * expression | Conditional of expression * expression * expression | Assign of { target : target; operator : assignment_operator; value : expression; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Update of { target : target; step : step; fixity : fixity; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Member of { receiver : expression; key : string; position : Lexer.source_position; span : span } | Index of { receiver : expression; key : expression; position : Lexer.source_position; span : span } | Call of { callee : expression; arguments : element list; position : Lexer.source_position; span : span } | Optional_member of { receiver : expression; key : string; position : Lexer.source_position; span : span } | Optional_index of { receiver : expression; key : expression; position : Lexer.source_position; span : span } | Optional_call of { callee : expression; arguments : element list; position : Lexer.source_position; span : span } | Chain of expression | Function of function_definition | Destructure of pattern * expression * Lexer.source_position | New of expression * element list * Lexer.source_position | Instance of string list * expression | Instance_of of expression * expression * string * Lexer.source_position

and element = Single of expression | Spread of expression * Lexer.source_position

and 'name function_shape = { name : 'name; parameters : parameters; locals : string list; base : Binding.t; statements : statement list; captures : bool; form : form; position : Lexer.source_position; number : function_number }

and function_definition = string option function_shape

and declared_function = string function_shape

and parameters = { names : parameter_name list; binding : parameter_binding }

and parameter_name = { name : string; position : Lexer.source_position }

and parameter_binding = Plain | Patterned of { items : defaulted_pattern list; rest : pattern option }

and defaulted_pattern = { pattern : pattern; default : expression option }

and pattern = Leaf of target | Array_pattern of array_item list * pattern option | Object_pattern of property_pattern list * pattern option

and array_item = Hole | Item of defaulted_pattern

and property_pattern = { key : string; value : defaulted_pattern }

and target = To_name of string * slot * Lexer.source_position | To_member of expression * string | To_index of { receiver : expression; key : expression; position : Lexer.source_position; span : span }

and statement = Expression of expression | Declare of binding * declarator list | Function_declaration of function_declaration | If of expression * statement * statement | While of while_loop | For of for_loop | For_of of for_of_loop | Block_statement of block | Return of expression | Throw of expression * Lexer.source_position | Try of try_statement | Switch of switch_statement | Break of label option | Continue of label option | Labelled of label * statement | Empty

and function_declaration = { definition : declared_function; slot : slot }

and label = int

and scope = { names : string list; base : Binding.t }

and block = { statements : statement list; scope : scope option; captures : bool }

and declarator = { pattern : pattern; init : expression option; position : Lexer.source_position }

and for_loop = { labels : int list; names : string list; base : Binding.t; init : statement; test : expression option; update : expression option; body : statement; captures : bool }

and for_of_loop = { labels : int list; binding : binding; pattern : pattern; names : string list; base : Binding.t; iterable : expression; body : statement; captures : bool; position : Lexer.source_position }

and switch_statement = { discriminant : expression; cases : case list; scope : scope option; captures : bool }

and case = { test : expression option; statements : statement list }

and try_statement = { block : block; handler : catch_clause option; finalizer : block option }

and catch_clause = { bound : (pattern * scope) option; body : block; captures : bool; position : Lexer.source_position }

and while_loop = { test : expression; body : statement; order : test_placement; labels : int list }

and object_part = Field of property | Object_spread of expression * Lexer.source_position

and property = { key : string; value : expression }

let parsed_scope names : scope = { names; base = Binding.unminted }

type library = Core | Canvas

type program = block

let pattern_bindings (pattern : pattern) : parameter_name list =
  let rec add names (pattern : pattern) =
    match pattern with
    | Leaf (To_name (name, _, position)) -> ({ name; position } : parameter_name) :: names
    | Leaf (To_member _ | To_index _) -> names
    | Array_pattern (items, rest) ->
      add_rest (List.fold_left (fun names item -> match item with Item { pattern = inner; _ } -> add names inner | Hole -> names) names items) rest
    | Object_pattern (properties, rest) ->
      add_rest (List.fold_left (fun names (property : property_pattern) -> add names property.value.pattern) names properties) rest
  and add_rest names rest = match rest with Some inner -> add names inner | None -> names in
  (List.rev (add [] pattern))

let pattern_names (pattern : pattern) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) (pattern_bindings pattern)

let parameter_names (parameters : parameters) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) parameters.names

let global_names (library : library) : string list =
  let core =
    [ "console"; "Math"; "Object"; "String"; "Array"; "Number"; "NaN"; "Infinity"; "setTimeout"; "setInterval"; "clearTimeout"; "clearInterval";
      "Error"; "TypeError"; "RangeError"; "ReferenceError"; "SyntaxError"; "Map"; "Set"; "print_line" ]
  in
  let canvas =
    [ "background"; "fill"; "noFill"; "stroke"; "noStroke"; "line"; "rect"; "circle"; "ellipse"; "polygon"; "text"; "forward"; "back"; "turn";
      "penUp"; "penDown"; "goto"; "mouseX"; "mouseY"; "keyIsDown"; "onClick"; "onCollect" ]
  in
  match library with Core -> core | Canvas -> Long_lists.append core canvas

let is_console_log (callee : expression) : bool =
  match callee with Member { receiver = Name ("console", Global _, _); key = "log"; _ } | Name ("print_line", Global _, _) -> true | _ -> false
