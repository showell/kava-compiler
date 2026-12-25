type spelling = Integer | Decimal

type break = Same_line | New_line

type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string * Source_position.t | Template_middle of string * Source_position.t | Template_tail of string | End

type token = { kind : token_kind; position : Source_position.t; before : break; end_offset : int }

type fault = { why : string; position : Source_position.t }

val tokens : string -> (token list, fault) result
