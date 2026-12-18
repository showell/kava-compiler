type spelling = Integer | Decimal

type break = Same_line | New_line

type origin = Written | Desugared

type source_position = { line : int; column : int; offset : int; origin : origin }

type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string * source_position | Template_middle of string * source_position | Template_tail of string | End

type token = { kind : token_kind; position : source_position; before : break; end_offset : int }

type fault = { why : string; position : source_position }

val tokens : string -> (token list, fault) result
