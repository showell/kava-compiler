(* The lexer (lexer.ml): a source's text to its tokens, or the first fault. *)

type spelling = Integer | Decimal

type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string | Template_middle of string | Template_tail of string | End

(* Whether a line break comes before a token. *)
type break = Same_line | New_line

(* Where something starts in the source: its line and its column (bytes),
   each counted from 1. *)
type source_position = { line : int; column : int }

(* A token: its kind, where it starts, the break before it, and where a
   template piece's closing backquote or `${` is (any other token's own
   position). *)
type token = { kind : token_kind; position : source_position; before : break; opens : source_position }

type fault = { why : string; position : source_position }

(* The text's tokens, in order, the last always End; or the first fault. *)
val tokens_of : string -> (token list, fault) result
