open Ast

type local = Binding.t

type temporary = Temporary of int [@@unboxed]

type hold = Hold of int [@@unboxed]

type kept = Given_to_its_place | Until_statement_end of temporary | Until_scope_end of hold

type counted = { shares : bool; kept : kept }

type builtin =
  | Div_trunc
  | Div_floor
  | Wrap_i32
  | To_i32
  | To_i64
  | To_number
  | Number_of_text
  | Math of string

type old_text = Old_kept | Old_dropped

type append = In_place | Joined of { old_held : bool; old : old_text }

type exit = Break_to of int | Continue_to of int

type key

type statement_key

type expression = { form : form; key : key; position : Lexer.source_position option }

and form =
  | Constant_text of string
  | Integer_constant of int64
  | Number_constant of float
  | Boolean_constant of bool
  | Read of local
  | Counted of counted * expression
  | Unary of unary_operator * expression
  | Binary of binary_operator * expression * expression
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_of of made
  | Text_length of expression
  | Text_slice of { text : expression; from : expression; upto : expression; at : Lexer.source_position }
  | Array_literal of expression list
  | Array_length of expression
  | Item of { array : expression; index : expression }
  | Store_item of { array : expression; index : expression; value : expression; old : old_text }
  | Push of { array : expression; value : expression }
  | Joined_items of { array : expression; separator : expression; at : Lexer.source_position }
  | Program_arguments
  | Call of { callee : Binding.t; arguments : expression list }
  | Builtin of { builtin : builtin; arguments : expression list; at : Lexer.source_position }
  | Logical of { operator : logical_operator; left : expression; right : part }
  | Conditional of { test : expression; arms : arms }
  | Write of { place : place; value : expression }
  | Compound of { place : place; operator : binary_operator; value : expression }
  | Step of { place : place; step : step; fixity : fixity }

and piece = Text_piece of expression | Made of made

and made = Of_integer of expression | Of_boolean of expression | Of_number of expression | Of_value of expression

and arms = Selectable of expression * expression | Branched of part * part

and place = local

and part = { run : expression; then_dropped : temporary list }

type statement =
  | Run of part
  | Print of part
  | Declare of { local : local; value : part; held : hold option; position : Lexer.source_position }
  | Text_write of { place : place; value : part; old : old_text; position : Lexer.source_position }
  | Text_append of { place : place; right : piece; then_dropped : temporary list; append : append; position : Lexer.source_position }
  | If of { test : part; yes : block; no : block; key : statement_key }
  | Loop of { test_first : part option; body : block; update : statement list; test_after : part option; labels : int list; key : statement_key }
  | Items of { array : part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { discriminant : part; discriminant_held : hold option; cases : case list }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : part option; releases : hold list }

and block = { statements : statement list; holds : hold list }

and case = { test : part option; body : block }

type function_body = { binding : Binding.t; parameters : local list; held_parameters : (local * hold) list; body : block }

type program = { functions : function_body list; entry : block }

type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

val other_expression : string

val builtin_text : builtin -> string

val expressions : program -> expression list

val top_functions : Program_facts.t -> (Binding.t * Program_facts.top_function) list

val of_program : Kava_program.read -> Program_facts.t -> String_counts.t -> (program, refusal) result

val writes : expression -> bool

val node_key : Ast.expression -> key

module Key_table : Hashtbl.S with type key = key

val natural : Program_facts.t -> expression -> Value_kind.t option

val arm_kind : Program_facts.t -> expression -> Value_kind.t option

val compared : Program_facts.t -> operator:binary_operator -> expression -> expression -> Node_kinds.compared

val is_number : Program_facts.t -> expression -> bool

val planned :
  Program_facts.t -> Trap_census.census -> budget:If_conversion.budget -> constant_kind:(Binding.t -> Value_kind.t option) -> kind:Value_kind.t -> expression -> If_conversion.plan

val planned_step : Program_facts.t -> constant_kind:(Binding.t -> Value_kind.t option) -> is_target_local:(Binding.t -> bool) -> statement_key -> If_conversion.step_plan

val inlining_plan :
  Inlining.t -> context:Inlining.context -> in_start:bool -> read_literal:(Binding.t -> Ast.expression option) -> expression -> Binding.t -> Inlining.plan option

type limit = Constant_limit of int64 | Local_limit of local | Length_limit of local

type span = { index : local; limit : limit; arrays : local list; accesses : (key * local) list; span_at : Lexer.source_position option }

val loop_span : lays_out:(Kava_types.shape -> bool) -> Program_facts.t -> statement_key -> span option
