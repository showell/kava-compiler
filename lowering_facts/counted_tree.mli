open Ast

type local = {
  local : int;
  name : string;
  cls : Classes.t option;
  binding : Binding.t; (* debt q283: loop spans, if-conversion and inlining find a local's facts by its binding until column 0's commits 6, 7 and 9 *)
}

type temporary = Temporary of int [@@unboxed]

type hold = Hold of int [@@unboxed]

type kept = Given_to_its_place | Until_statement_end of temporary | Until_scope_end of hold

type counted = { shares : bool; kept : kept }

type old_text = Old_kept | Old_dropped

type append = In_place | Joined of { old_held : bool; old : old_text }

type exit = Break_to of int | Continue_to of int

type key

type statement_key

type func = {
  func : int;
  name : string;
  parameters : Classes.t list;
  result : Classes.t option;
  binding : Binding.t; (* debt q283: x86 asks Inlining for a call's plan by its callee's binding until it decides inlining over the tree (column 0, commit 9) *)
}

type check = Proved_safe | Written | Divisor_tested of Trap_census.division_tests | Kept

type trapped = { trap : Trap.t; check : check; message : Trap_texts.messages }

type 'form node = { form : 'form; key : key; position : Lexer.source_position option }

type 'run part = { run : 'run; then_dropped : temporary list }

type integer = integer_form node

and number = number_form node

and boolean = boolean_form node

and text = text_form node

and array = array_form node

and effect = effect_form node

and value = Integer of integer | Number of number | Boolean of boolean | Text of text | Array of array | Effect of effect

and 'form common =
  | Read of local
  | Write of { place : local; value : 'form node }
  | Call of { callee : func; arguments : value list }
  | Item of { array : array; index : integer; trapped : trapped option }
  | Store_item of { array : array; index : integer; value : 'form node; old : old_text; trapped : trapped option }
  | Conditional of { test : boolean; arms : 'form arms }

and 'form arms = Selectable of 'form node * 'form node | Branched of 'form node part * 'form node part

and integer_form =
  | Integer_constant of int64
  | Integer_common of integer_form common
  | Negated of { value : integer; trapped : trapped option }
  | Bit_not of integer
  | Arithmetic of { operator : binary_operator; left : integer; right : integer; trapped : trapped option }
  | Integer_compound of { place : local; operator : binary_operator; value : integer; trapped : trapped option }
  | Integer_step of { place : local; step : step; fixity : fixity; trapped : trapped option }
  | Text_length of text
  | Array_length of array
  | Pushed of { array : array; value : value }
  | Divided of { floored : bool; left : integer; right : integer; at : Lexer.source_position; trapped : trapped }
  | Wrapped of { value : integer; at : Lexer.source_position; trapped : trapped option }
  | Converted of { width : Kava_integers.integer_type; source : convertible; at : Lexer.source_position; trapped : trapped option }
  | Integer_math of { name : string; arguments : integer list; trapped : trapped option }

and convertible = Text_number of text | Integer_source of integer | Number_source of number

and number_form =
  | Number_constant of float
  | Number_common of number_form common
  | Widened of integer
  | Number_negated of number
  | Number_arithmetic of binary_operator * number * number
  | Number_compound of { place : local; operator : binary_operator; value : number }
  | Number_step of { place : local; step : step; fixity : fixity }
  | To_number of { value : number; at : Lexer.source_position; trapped : trapped option }
  | Number_math of { name : string; arguments : number list }

and boolean_form =
  | Boolean_constant of bool
  | Boolean_common of boolean_form common
  | Not of boolean
  | Integer_truth of integer
  | Number_truth of number
  | Text_truth of text
  | Compared of compared
  | Logical of { operator : logical_operator; left : boolean; right : boolean part }

and compared =
  | Integers_compared of binary_operator * integer * integer
  | Booleans_equal of { equal : bool; left : boolean; right : boolean }
  | Texts_compared of binary_operator * text * text
  | Numbers_compared of binary_operator * number * number
  | Never_equal of { unequal : bool; left : value; right : value }

and text_form =
  | Constant_text of string
  | Text_common of text_form common
  | Counted of counted * text
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_of of made
  | Text_slice of { text : text; from : slice_end; upto : slice_end }
  | Joined_items of { array : array; separator : text }

and slice_end = Literal_end of int64 | Integer_end of integer

and piece = Text_piece of text | Made of made

and made = Of_integer of integer | Of_boolean of boolean | Of_number of number

and array_form = { items : Classes.t; made : array_made }

and array_made = Array_common of array_form common | Array_literal of value list | Program_arguments

and effect_form = Effect_call of { callee : func; arguments : value list }

type 'form case_test = Equal_to of 'form node part | Never_equal_to of value part

type statement =
  | Run of value part
  | Print of text part
  | Declare of { local : local; value : value part; held : hold option; position : Lexer.source_position }
  | Text_write of { place : local; value : text part; old : old_text; position : Lexer.source_position }
  | Text_append of { place : local; right : piece; then_dropped : temporary list; append : append; position : Lexer.source_position }
  | If of { test : boolean part; yes : block; no : block; key : statement_key }
  | Loop of { test_first : boolean part option; body : block; update : statement list; test_after : boolean part option; labels : int list; key : statement_key }
  | Items of { array : array part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { switched : switched; discriminant_held : hold option }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : value part option; releases : hold list }

and switched = Integer_switch of integer part * integer_form case list | Text_switch of text part * text_form case list

and 'form case = { test : 'form case_test option; body : block }

and block = { statements : statement list; holds : hold list }

type function_body = { signature : func; parameters : local list; held_parameters : (local * hold) list; body : block }

type program = { functions : function_body list; entry : block }

type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

val counted_nodes : program -> (counted * key * key) list

val top_functions : Program_facts.t -> (Binding.t * Program_facts.top_function) list

val of_program : Kava_program.read -> Program_facts.t -> String_counts.t -> Trap_census.census -> (program, refusal) result

val writes : 'form node -> bool

val value_writes : value -> bool

val piece_writes : piece -> bool

val node_key : Ast.expression -> key

module Key_table : Hashtbl.S with type key = key

val planned :
  Program_facts.t -> Trap_census.census -> budget:If_conversion.budget -> constant_kind:(Binding.t -> Value_kind.t option) -> kind:Value_kind.t -> 'form node -> If_conversion.plan

val planned_step : Program_facts.t -> constant_kind:(Binding.t -> Value_kind.t option) -> is_target_local:(Binding.t -> bool) -> statement_key -> If_conversion.step_plan

val inlining_plan :
  Inlining.t -> context:Inlining.context -> in_start:bool -> read_literal:(Binding.t -> Ast.expression option) -> 'form node -> Binding.t -> Inlining.plan option

type limit = Constant_limit of int64 | Local_limit of Binding.t | Length_limit of Binding.t

type span = { index : Binding.t; limit : limit; arrays : Binding.t list; accesses : (key * Binding.t) list; span_at : Lexer.source_position option }

val loop_span : lays_out:(Kava_types.shape -> bool) -> Program_facts.t -> statement_key -> span option
