(* Cut over from the transpiler's output for js/roc/Ast.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

type binary_operator = Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type logical_operator = And | Or | Nullish

type assignment_operator = Set | Combine of binary_operator | Logically of logical_operator

type fixity = Prefix | Postfix

type form = Ordinary | Makes_instances | Method

(* A function's number, unique in its program's parse: the parser's
   next_number when the function was finished (docs/MIDDLE_TYPES.md, F2). *)
type function_number = int

(* A name's slot. A Local's [binding] is its declaration's identity
   (docs/MIDDLE_TYPES.md, F7): Binding.nth of the base of the scope [hops]
   out and [index]. *)
type slot = Unresolved | Local of { hops : int; index : int; binding : Binding.t } | Global of int | Undeclared

type binding = Let | Const | Self_name

(* Where a while loop tests: before its body (`while`) or after it (`do`). *)
type test_placement = Test_first | Test_after

type step = Increment | Decrement

type unary_operator = Not | Negate | Plus | Type_of | Bit_not

(* The bytes a node spans (docs/MIDDLE_TYPES.md, F6): its first token's
   offset, and the offset past its last token. Only the ten nodes a trap
   may wrap carry one: Binary, Unary, Assign, Update, Call, Index, Member
   and the three optional forms. A Binary starts where its left operand's
   level began, a leading `(` included; a node the class desugaring builds
   takes its class keyword's span (or a `super.m` member, its `super`'s). *)
type span = { start_offset : int; end_offset : int }

(* An Assign's and an Update's [position] is the node's own: an Assign's
   and a postfix Update's at its target's first token, a prefix Update's at
   its operator. [operator_position] is its operator's (docs/MIDDLE_TYPES.md, F3),
   so for a prefix Update the two are equal. *)
type expression = Number of float * Lexer.spelling * Lexer.source_position | Text of string | Template of string list * expression list * Lexer.source_position list | Boolean of bool | Null | Undefined | Name of string * slot * Lexer.source_position | Array_lit of element list * Lexer.source_position | Object_lit of object_part list * Lexer.source_position | Unary of { operator : unary_operator; operand : expression; position : Lexer.source_position; span : span } | Binary of { operator : binary_operator; left : expression; right : expression; position : Lexer.source_position; span : span } | Logical of logical_operator * expression * expression | Conditional of expression * expression * expression | Assign of { target : target; operator : assignment_operator; value : expression; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Update of { target : target; step : step; fixity : fixity; position : Lexer.source_position; operator_position : Lexer.source_position; span : span } | Member of { receiver : expression; key : string; position : Lexer.source_position; span : span } | Index of { receiver : expression; key : expression; position : Lexer.source_position; span : span } | Call of { callee : expression; arguments : element list; position : Lexer.source_position; span : span } | Optional_member of { receiver : expression; key : string; position : Lexer.source_position; span : span } | Optional_index of { receiver : expression; key : expression; position : Lexer.source_position; span : span } | Optional_call of { callee : expression; arguments : element list; position : Lexer.source_position; span : span } | Chain of expression | Function of function_definition | Destructure of pattern * expression * Lexer.source_position | New of expression * element list * Lexer.source_position | Instance of string list * expression | Instance_of of expression * expression * string * Lexer.source_position

and element = Single of expression | Spread of expression * Lexer.source_position

(* A function: its name, of type ['name]; its parameters; its locals
   (every name its scope declares, its parameters first) and their scope's
   base (F7: a local's binding is Binding.nth base index); its body;
   whether a function inside it captures its scope; its form; where it
   starts; and its number, the key of its facts. A declaration's name is required and an expression's is not, so
   each has its own ['name] (function_definition, declared_function) and the
   name is stored once. *)
and 'name function_shape = { name : 'name; parameters : parameters; locals : string list; base : Binding.t; statements : statement list; captures : bool; form : form; position : Lexer.source_position; number : function_number }

(* A function expression's, a method's or a class's function: its name is
   None when it is anonymous. *)
and function_definition = string option function_shape

(* A function declaration's function: its name is required. *)
and declared_function = string function_shape

(* A function's parameters: their names in order, each with where it is
   bound, and how they bind. *)
and parameters = { names : parameter_name list; binding : parameter_binding }

(* A parameter's name and the position of the name as written (Desugared
   for a name the class desugaring adds: `this`, `#arguments`;
   docs/MIDDLE_TYPES.md, F1). *)
and parameter_name = { name : string; position : Lexer.source_position }

and parameter_binding = Plain | Patterned of { items : defaulted_pattern list; rest : pattern option }

(* A pattern and its default (`pattern = default`), as a parameter, an
   array pattern's item or an object pattern's property binds it. *)
and defaulted_pattern = { pattern : pattern; default : expression option }

and pattern = Leaf of target | Array_pattern of array_item list * pattern option | Object_pattern of property_pattern list * pattern option

and array_item = Hole | Item of defaulted_pattern

and property_pattern = { key : string; value : defaulted_pattern }

and target = To_name of string * slot * Lexer.source_position | To_member of expression * string | To_index of { receiver : expression; key : expression; position : Lexer.source_position; span : span }  (* the Index node's position (its `[`) and span *)

and statement = Expression of expression | Declare of binding * declarator list | Function_declaration of function_declaration | If of expression * statement * statement | While of while_loop | For of for_loop | For_of of for_of_loop | Block_statement of block | Return of expression | Throw of expression * Lexer.source_position | Try of try_statement | Switch of switch_statement | Break of label option | Continue of label option | Labelled of label * statement | Empty

(* A function declaration: its function (which holds its name) and the
   slot the name is bound in. *)
and function_declaration = { definition : declared_function; slot : slot }

(* A label's number: its place among the labels in force where it is used. *)
and label = int

(* The scope a block, a switch's cases or a catch clause opens: the names
   it declares (it may hold none: `let [] = x;`) and their base (F7), which
   Resolve mints (the parser's is Binding.unminted). A node that opens no
   scope has none, and so no base at all. *)
and scope = { names : string list; base : Binding.t }

(* A block: its statements; its scope, when it declares any; and whether a
   function inside it captures that scope. *)
and block = { statements : statement list; scope : scope option; captures : bool }

and declarator = { pattern : pattern; init : expression option; position : Lexer.source_position }

(* A loop's [base] is its [names]' scope's (F7). *)
and for_loop = { labels : int list; names : string list; base : Binding.t; init : statement; test : expression option; update : expression option; body : statement; captures : bool }

and for_of_loop = { labels : int list; binding : binding; pattern : pattern; names : string list; base : Binding.t; iterable : expression; body : statement; captures : bool; position : Lexer.source_position }

(* A switch's cases share one scope, as a block's statements do. *)
and switch_statement = { discriminant : expression; cases : case list; scope : scope option; captures : bool }

(* A switch case: its test, the value of `case value:` (None for
   `default:`), and its statements. *)
and case = { test : expression option; statements : statement list }

(* A try statement: its block, its `catch` clause and its `finally` block,
   each of the last two if it has one. *)
and try_statement = { block : block; handler : catch_clause option; finalizer : block option }

(* A catch clause: its binding, the pattern of `catch (pattern)` with the
   scope of the names it binds, or none for `catch` alone; and its body. *)
and catch_clause = { bound : (pattern * scope) option; body : block; captures : bool; position : Lexer.source_position }

and while_loop = { test : expression; body : statement; order : test_placement; labels : int list }

and object_part = Field of property | Object_spread of expression * Lexer.source_position

and property = { key : string; value : expression }

(* A scope as the parser writes it, its base unminted until Resolve. *)
let parsed_scope names : scope = { names; base = Binding.unminted }

type library = Core | Canvas

type program = block

(* The names a pattern binds, in order, each with its position. *)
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

(* The names a pattern binds, in order. *)
let pattern_names (pattern : pattern) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) (pattern_bindings pattern)

(* A parameter list's names alone, in order. *)
let parameter_names (parameters : parameters) : string list = Long_lists.map (fun (bound : parameter_name) -> bound.name) parameters.names

(* The names a program may use without declaring them: the core's, and in
   a canvas program the canvas's after them. *)
let global_names (library : library) : string list =
  let core =
    [ "console"; "Math"; "Object"; "String"; "Array"; "Number"; "NaN"; "Infinity"; "setTimeout"; "setInterval"; "clearTimeout"; "clearInterval";
      "Error"; "TypeError"; "RangeError"; "ReferenceError"; "SyntaxError"; "Map"; "Set" ]
  in
  let canvas =
    [ "background"; "fill"; "noFill"; "stroke"; "noStroke"; "line"; "rect"; "circle"; "ellipse"; "polygon"; "text"; "forward"; "back"; "turn";
      "penUp"; "penDown"; "goto"; "mouseX"; "mouseY"; "keyIsDown"; "onClick"; "onCollect" ]
  in
  match library with Core -> core | Canvas -> Long_lists.append core canvas
