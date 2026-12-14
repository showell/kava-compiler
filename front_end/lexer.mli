(* The lexer (lexer.ml): a source's text to its tokens, or the first fault. *)

type spelling = Integer | Decimal

(* Whether a line break comes before a token. *)
type break = Same_line | New_line

(* Where something starts in the source: its line and its column (bytes),
   each counted from 1. *)
type source_position = { line : int; column : int }

(* A template's head or middle holds its text and where its `${` is (the
   place of the substitution it opens); a whole or a tail, its text. *)
type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string * source_position | Template_middle of string * source_position | Template_tail of string | End

(* Roc's `==` on Lexer.TokenKind (the transpiled middle layers'): a
   template head's or middle's text alone, its substitution place not
   compared, as Roc's kinds hold none; a number by IEEE equality. *)
val token_kind_is_eq : token_kind -> token_kind -> bool

(* A token: its kind, where it starts, the break before it, and the byte
   offset just past its last byte (a template head's or middle's `${`
   included; End's is the text's length). *)
type token = { kind : token_kind; position : source_position; before : break; end_offset : int }

type fault = { why : string; position : source_position }

(* The text's tokens, in order, the last always End; or the first fault. *)
val tokens : string -> (token list, fault) result

(* The same tokens, each with the byte its step began at and the byte
   after the step ended (KavaTokens' spans: front_end/kava_tokens.ml). *)
val spanned_tokens : string -> ((token * int * int) list, fault) result
