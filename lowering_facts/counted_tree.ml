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

type append = In_place | Joined of { old_held : bool }

type exit = Break_to of int | Continue_to of int

type expression = { form : form; source : Ast.expression }

and form =
  | Constant_text of string
  | Integer_constant of int64
  | Number_constant of float
  | Boolean_constant of bool
  | Read of local
  | Read_global of Binding.t
  | Counted of counted * expression
  | Unary of unary_operator * expression
  | Binary of binary_operator * expression * expression
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_of of made
  | Text_length of expression
  | Text_slice of { text : expression; from : expression; upto : expression }
  | Array_literal of expression list
  | Array_length of expression
  | Item of { array : expression; index : expression }
  | Store_item of { array : expression; index : expression; value : expression; old : old_text }
  | Push of { array : expression; value : expression }
  | Joined_items of { array : expression; separator : expression }
  | Program_arguments
  | Call of { callee : Binding.t; arguments : expression list }
  | Builtin of builtin * expression list
  | Logical of { operator : logical_operator; left : expression; right : part }
  | Conditional of { test : expression; arms : arms }
  | Write of { place : place; value : expression }
  | Compound of { place : place; operator : binary_operator; value : expression }
  | Step of { place : place; step : step; fixity : fixity }

and piece = Text_piece of expression | Made of made

and made = Of_integer of expression | Of_boolean of expression | Of_number of expression

and arms = Selectable of expression * expression | Branched of part * part

and place = To_local of local | To_global of Binding.t

and part = { run : expression; then_dropped : temporary list }

type printed = Printed_text of string | Printed_value of expression

type statement =
  | Run of part
  | Print of { printed : printed list; then_dropped : temporary list }
  | Declare of { local : local; value : part; held : hold option }
  | Text_write of { place : place; value : part; old : old_text }
  | Text_append of { place : place; right : part; append : append }
  | If of { test : part; yes : block; no : block }
  | Loop of { test_first : part option; body : block; update : part option; test_after : part option; labels : int list; source : Ast.statement }
  | Items of { array : part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { discriminant : part; discriminant_held : hold option; cases : case list }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : part option; releases : hold list }

and block = { statements : statement list; holds : hold list }

and case = { test : part option; body : block }

type function_body = { binding : Binding.t; parameters : local list; held_parameters : (local * hold) list; body : block; source : Ast.declared_function }

type program = { functions : function_body list; entry : block }
