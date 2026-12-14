(* The lexer (lexer.ml): a source's text to its tokens, or the first fault. *)

type spelling = Integer | Decimal

(* Whether a line break comes before a token. *)
type break = Same_line | New_line

(* Where a position comes from (docs/MIDDLE_TYPES.md, F1): the text as
   written (the lexer's and so the parser's), or the class desugaring, which
   builds nodes no text spells and gives them its class keyword's place.
   Only a Written position is ever a key. *)
type origin = Written | Desugared

(* Where something starts in the source: its line and its column (bytes),
   each counted from 1, its byte offset, counted from 0 (F5), and its
   origin (F1). *)
type source_position = { line : int; column : int; offset : int; origin : origin }

(* A template's head or middle holds its text and where its `${` is (the
   place of the substitution it opens); a whole or a tail, its text. *)
type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string * source_position | Template_middle of string * source_position | Template_tail of string | End

(* A token: its kind, where it starts, the break before it, and the byte
   offset just past its last byte (a template head's or middle's `${`
   included; End's is the text's length). *)
type token = { kind : token_kind; position : source_position; before : break; end_offset : int }

type fault = { why : string; position : source_position }

(* The text's tokens, in order, the last always End; or the first fault. *)
val tokens : string -> (token list, fault) result

