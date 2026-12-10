(* Cut over from the transpiler's output for js/roc/Ast.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc

type binary_operator = Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type logical_operator = And | Or | Nullish

type assignment_operator = Set | Combine of binary_operator | Logically of logical_operator

type fixity = Prefix | Postfix

type capture = Captures | Captures_nothing

type form = Ordinary | Makes_instances | Method

type slot = Unresolved | Local of { hops : int; index : int } | Global of int | Undeclared

type binding = Let | Const | Self_name

type scoping = Scoped of Rstr.t Rlist.t | Unscoped

type label = Unlabelled | Named of int

type while_test_placement = 
(* port-suspect 2 anonymous-union-type: named for the union in WhileLoop's field order (Roc line 567) *)
Test_first | Test_after

type step = Increment | Decrement

type unary_operator = Not | Negate | Plus | Type_of | Bit_not

type expression = Number of float * Lexer.spelling | Text of Rstr.t | Template of Rstr.t Rlist.t * expression Rlist.t * Lexer.source_position Rlist.t | Boolean of bool | Null | Undefined | Name of Rstr.t * slot * Lexer.source_position | Array_lit of element Rlist.t * Lexer.source_position | Object_lit of object_part Rlist.t | Unary of unary_operator * expression * Lexer.source_position | Binary of binary_operator * expression * expression * Lexer.source_position | Logical of logical_operator * expression * expression | Conditional of expression * expression * expression | Assign of target * assignment_operator * expression * Lexer.source_position | Update of target * step * fixity * Lexer.source_position | Member of expression * Rstr.t * Lexer.source_position | Index of expression * expression * Lexer.source_position | Call of expression * element Rlist.t * Lexer.source_position | Optional_member of expression * Rstr.t * Lexer.source_position | Optional_index of expression * expression * Lexer.source_position | Optional_call of expression * element Rlist.t * Lexer.source_position | Chain of expression | Function of function_definition | Destructure of pattern * expression * Lexer.source_position | New of expression * element Rlist.t * Lexer.source_position | Instance of Rstr.t Rlist.t * expression | Instance_of of expression * expression * Rstr.t * Lexer.source_position

and element = Single of expression | Spread of expression * Lexer.source_position

and function_definition = { function_name : Rstr.t; function_parameters : Rstr.t Rlist.t; function_binding : parameter_binding; function_names : Rstr.t Rlist.t; function_statements : statement Rlist.t; function_capture : capture; function_form : form; function_position : Lexer.source_position }

and parameter_binding = Plain | Patterned of { items : parameter Rlist.t; rest : rest }

and parameter = { parameter_pattern : pattern; parameter_default : default }

and default = Defaulted of expression | No_default

and pattern = Leaf of target | Array_pattern of array_item Rlist.t * rest | Object_pattern of property_pattern Rlist.t * rest

and array_item = Hole | Item of pattern * default

and property_pattern = { property_pattern_key : Rstr.t; property_pattern_pattern : pattern; property_pattern_default : default }

and rest = Rest_of of pattern | No_rest

and target = To_name of Rstr.t * slot * Lexer.source_position | To_member of expression * Rstr.t | To_index of expression * expression

and statement = Expression of expression | Declare of binding * declarator Rlist.t | Function_declaration of function_definition * slot | If of expression * statement * statement | While of while_loop | For of for_loop | For_of of for_of_loop | Block_statement of block | Return of expression | Throw of expression * Lexer.source_position | Try of try_statement | Switch of switch_statement | Break of label | Continue of label | Labelled of int * statement | Empty

and block = { block_statements : statement Rlist.t; block_scoping : scoping; block_capture : capture }

and declarator = { declarator_pattern : pattern; declarator_init : init; declarator_position : Lexer.source_position }

and init = Initialized of expression | Uninitialized

and for_loop = { for_labels : int Rlist.t; for_names : Rstr.t Rlist.t; for_init : statement; for_test : test; for_update : updater; for_body : statement; for_capture : capture }

and test = Tested of expression | Always

and updater = Updated of expression | No_update

and for_of_loop = { for_of_labels : int Rlist.t; for_of_binding : binding; for_of_pattern : pattern; for_of_names : Rstr.t Rlist.t; for_of_iterable : expression; for_of_body : statement; for_of_capture : capture; for_of_position : Lexer.source_position }

and switch_statement = { switch_discriminant : expression; switch_cases : case Rlist.t; switch_scoping : scoping; switch_capture : capture }

and case = { case_test : switch_case_condition; case_statements : statement Rlist.t }

and switch_case_condition = 
(* port-suspect 2 anonymous-union-type: named for the union in Case's field test (Roc line 696) *)
Matches of expression | Otherwise

and try_statement = { block : block; handler : try_statement_handler; finalizer : try_statement_finalizer }

and try_statement_finalizer = 
(* port-suspect 2 anonymous-union-type: named for the union in TryStatement's field finalizer (Roc line 674) *)
Finally of block | No_finally

and try_statement_handler = 
(* port-suspect 2 anonymous-union-type: named for the union in TryStatement's field handler (Roc line 673) *)
Caught of catch_clause | Uncaught

and catch_clause = { catch_parameter : catch_clause_parameter; catch_names : Rstr.t Rlist.t; catch_body : block; catch_capture : capture; catch_position : Lexer.source_position }

and catch_clause_parameter = 
(* port-suspect 2 anonymous-union-type: named for the union in CatchClause's field parameter (Roc line 680) *)
Bound of pattern | Unbound

and while_loop = { while_test : expression; while_body : statement; while_order : while_test_placement; while_labels : int Rlist.t }

and object_part = Field of property | Object_spread of expression * Lexer.source_position

and property = { property_key : Rstr.t; property_value : expression }

type library = Core | Canvas

type program = block

let binding_is_eq (a : binding) (b : binding) =
match (a, b) with
| Let, Let -> true
| Const, Const -> true
| Self_name, Self_name -> true
| _ -> false

let rec pattern_names (pattern : pattern) : Rstr.t Rlist.t =
begin
let rest_names = (fun rest ->
(match rest with
| Rest_of (inner) -> ((pattern_names (inner)))
| No_rest -> (Rlist.empty))) in
(match pattern with
| Leaf (To_name (name, _, _)) -> ((Rlist.of_list [ name ]))
| Leaf (_) -> (Rlist.empty)
| Array_pattern (items, rest) -> (begin
let names = ref (Rlist.empty) in
Rlist.iter (items) (fun item ->
begin
(match item with
| Item (inner, _) -> (begin
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 200) *)
(Rlist.concat (!names) ((pattern_names (inner))));
()
end)
| Hole -> (()))
end);
(Rlist.concat (!names) ((rest_names (rest))))
end)
| Object_pattern (properties, rest) -> (begin
let names = (Rlist.empty) in
let names = Rlist.fold_left (fun names property ->
begin
let names = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 210) *)
(Rlist.concat (names) ((pattern_names ((property : property_pattern).property_pattern_pattern)))) in
names
end) names (properties) in
(Rlist.concat (names) ((rest_names (rest))))
end))
end

(* port-suspect 4 long-function: 53 lines (Roc line 310) *)
let global_names_of (library : library) : Rstr.t Rlist.t =
begin
let core = (Rlist.of_list [ "console"; "Math"; "Object"; "String"; "Array"; "Number"; "NaN"; "Infinity"; "setTimeout"; "setInterval"; "clearTimeout"; "clearInterval"; "Error"; "TypeError"; "RangeError"; "ReferenceError"; "SyntaxError"; "Map"; "Set" ]) in
(match library with
| Core -> (core)
| Canvas -> ((Rlist.concat (core) ((Rlist.of_list [ "background"; "fill"; "noFill"; "stroke"; "noStroke"; "line"; "rect"; "circle"; "ellipse"; "polygon"; "text"; "forward"; "back"; "turn"; "penUp"; "penDown"; "goto"; "mouseX"; "mouseY"; "keyIsDown"; "onClick"; "onCollect" ])))))
end
