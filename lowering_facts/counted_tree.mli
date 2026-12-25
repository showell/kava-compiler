
type held = Static of Classes.t | Dynamic

type local = {
  local : int;
  name : string;
  cls : held option;
}

type temporary = Temporary of int [@@unboxed]

type hold = Hold of int [@@unboxed]

type kept = Given_to_its_place | Until_statement_end of temporary | Until_scope_end of hold

type counted = { shares : bool; kept : kept }

type old_text = Old_kept | Old_dropped

type append = In_place | Joined of { old_held : bool; old : old_text }

type exit = Break_to of int | Continue_to of int

type key

type parameter = { parameter_class : held; parameter_at : Source_position.t; written : bool }

type func = {
  func : int;
  name : string;
  parameters : parameter list;
  result : held option;
  size : int;
  recursive : bool;
  defined_at : Source_position.t;
}

type call_site = { site : int; callee : func; loops : int; site_at : Source_position.t }

type passing = Literal_argument | Local_argument of { local : local; aliasable : bool } | Evaluated_argument

type limit = Constant_limit of int64 | Local_limit of local | Length_limit of local

type span = { span_id : int; index : local; limit : limit; arrays : local list; span_at : Source_position.t }

type proved_access = { span_id : int; proved_array : local }

type check = Proved_safe | Written | Divisor_tested of Trap_census.division_tests | Kept

type trapped = { trap : Trap.t; check : check; message : Trap_texts.messages }

type 'form node = { form : 'form; key : key; position : Source_position.t option }

type 'run part = { run : 'run; then_dropped : temporary list }

type integer = integer_form node

and number = number_form node

and boolean = boolean_form node

and text = text_form node

and array = array_form node

and effect = effect_form node

and dynamic = dynamic_form node

and value = Integer of integer | Number of number | Boolean of boolean | Text of text | Array of array | Effect of effect | Dynamic of dynamic

and 'form common =
  | Read of local
  | Call of { site : call_site; arguments : value list; passing : passing list }
  | Item of { array : array; index : integer; trapped : trapped option; proved : proved_access option }
  | Conditional of { test : boolean; arms : 'form arms }

and 'form arms = Selectable of 'form node * 'form node | Branched of 'form node part * 'form node part

and integer_form =
  | Integer_constant of int64
  | Integer_common of integer_form common
  | Negated of { value : integer; trapped : trapped option }
  | Bit_not of integer
  | Arithmetic of { operator : Operators.binary_operator; left : integer; right : integer; trapped : trapped option }
  | Text_length of text
  | Array_length of array
  | Pushed of { array : array; value : value }
  | Divided of { floored : bool; left : integer; right : integer; at : Source_position.t; trapped : trapped }
  | Wrapped of { value : integer; at : Source_position.t; trapped : trapped option }
  | Number_wrapped of { value : number; at : Source_position.t; trapped : trapped option }
  | Converted of { width : Kava_integers.integer_type; source : convertible; at : Source_position.t; trapped : trapped option }
  | Integer_math of { math : Ast.math_function; arguments : integer list; trapped : trapped option }

and convertible = Integer_source of integer | Number_source of number

and number_form =
  | Number_constant of float
  | Number_common of number_form common
  | Widened of integer
  | Number_negated of number
  | Number_arithmetic of Operators.binary_operator * number * number
  | To_number of { value : number; at : Source_position.t; trapped : trapped option }
  | Text_read of text
  | Number_of_dynamic of dynamic
  | Number_narrowed of narrowed
  | Number_math of { math : Ast.math_function; arguments : number list }

and boolean_form =
  | Boolean_constant of bool
  | Boolean_common of boolean_form common
  | Not of boolean
  | Integer_truth of integer
  | Number_truth of number
  | Text_truth of text
  | Compared of compared
  | Dynamic_truth of dynamic
  | Boolean_narrowed of narrowed
  | Logical of { operator : Operators.logical_operator; left : boolean; right : boolean part }

and compared =
  | Integers_compared of Operators.binary_operator * integer * integer
  | Booleans_equal of { equal : bool; left : boolean; right : boolean }
  | Texts_compared of Operators.binary_operator * text * text
  | Numbers_compared of Operators.binary_operator * number * number
  | Never_equal of { unequal : bool; left : value; right : value }
  | Dynamics_compared of Operators.binary_operator * dynamic * dynamic

and text_form =
  | Constant_text of string
  | Text_common of text_form common
  | Counted of counted * text
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_slice of { text : text; from : slice_end; upto : slice_end }
  | Joined_items of { array : array; separator : text }
  | Type_text of dynamic
  | Text_narrowed of narrowed

and slice_end = Literal_end of int64 | Integer_end of integer

and piece = Text_piece of text | Made of made

and made = Of_integer of integer | Of_boolean of boolean | Of_number of number | Of_dynamic of dynamic

and narrowed = { value : dynamic; trapped : trapped }

and array_form = { items : Classes.t; made : array_made }

and array_made = Array_common of array_form common | Array_literal of value list | Program_arguments

and effect_form = Effect_call of { site : call_site; arguments : value list; passing : passing list }

and dynamic_form =
  | Boxed of value
  | Dynamic_common of dynamic_form common
  | Undefined_value
  | Null_value
  | Dynamic_unary of Operators.unary_operator * dynamic
  | Dynamic_binary of Operators.binary_operator * dynamic * dynamic
  | Dynamic_logical of { operator : Operators.logical_operator; left : dynamic; right : dynamic part }

type write =
  | Assigned of { place : local; value : value }
  | Stored of { array : array; index : integer; value : value; old : old_text; trapped : trapped option; proved : proved_access option }
  | Integer_compound of { place : local; operator : Operators.binary_operator; value : integer; trapped : trapped option }
  | Number_compound of { place : local; operator : Operators.binary_operator; value : number }
  | Dynamic_compound of { place : local; operator : Operators.binary_operator; value : dynamic }
  | Integer_step of { place : local; step : Operators.step; trapped : trapped option }
  | Number_step of { place : local; step : Operators.step }
  | Dynamic_step of { place : local; step : Operators.step }

type 'form case_test = Equal_to of 'form node part | Never_equal_to of value part

type statement =
  | Run of value part
  | Print of text part
  | Print_dynamic of dynamic part
  | Write of { write : write part; position : Source_position.t }
  | Declare of { local : local; value : value part; held : hold option; position : Source_position.t }
  | Text_write of { place : local; value : text part; old : old_text; position : Source_position.t }
  | Text_append of { place : local; right : piece; then_dropped : temporary list; append : append; position : Source_position.t }
  | If of { test : boolean part; yes : block; no : block }
  | Loop of { test_first : boolean part option; body : block; update : statement list; test_after : boolean part option; labels : int list; span : span option }
  | Items of { array : array part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { switched : switched; discriminant_held : hold option }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : value part option; releases : hold list }

and switched = Integer_switch of integer part * integer_form case list | Text_switch of text part * text_form case list

and 'form case = { test : 'form case_test option; body : block }

and block = { statements : statement list; holds : hold list }

type function_body = { signature : func; parameters : local list; held_parameters : (local * hold) list; body : block; calls : call_site list }

type program = { functions : function_body list; entry : block; entry_size : int; entry_calls : call_site list; globals : local list; traps : Trap.t list }

val counted_nodes : program -> (counted * key * key) list

val top_functions : Program_facts.t -> (Binding.t * Program_facts.top_function) list

val of_program : Kava_program.read -> Program_facts.t -> String_counts.t -> Trap_census.census -> (program, Facts_refusal.refusal) result

val writes : 'form node -> bool

val value_writes : value -> bool

val piece_writes : piece -> bool

val node_key : Ast.expression -> key

module Key_table : Hashtbl.S with type key = key


