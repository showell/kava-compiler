(* A program's tokens as the reader reads them: an array, each token's
   start and end byte, and the table of where each bracket closes. Roc
   oracle: KavaTokens (kava/roc/KavaTokens.roc), with KavaState's token_at
   and past_closing. A token's start offset is its position's (F5), its end
   its end_offset (F6). *)

(* A token's index: its place in the array, counted from 0. The one home of
   the type: only this module makes one. *)
type index = private int

type t

(* The tokens of [text], the last always End; or the lexer's first fault. *)
val of_text : string -> (t, Lexer.fault) result

(* How many tokens there are, End included. *)
val count : t -> int

(* The first token's index, the one after [index], and [n] after it ([n]
   negative is kava's bug: Invalid_argument). *)
val first : index
val next : index -> index

(* The index before [index], or the first at the first (the Roc's
   saturating step back). *)
val previous : index -> index

(* The index [n] before [index], or the first (the Roc's minus_saturated). *)
val back : index -> int -> index
val plus : index -> int -> index

(* End's index, the last. *)
val end_index : t -> index

(* The token at [index]; End at or past the end, as KavaState's token_at. *)
val get : t -> index -> Lexer.token

(* The byte where the token at [index] starts, and the byte past its end;
   End's at or past the end (both the text's length). *)
val start_offset : t -> index -> int
val end_offset : t -> index -> int

(* The index past the bracket that closes the one at [index], exactly as
   KavaState.past_closing counts: `(`, `[`, `{` and a template's head open;
   `)`, `]`, `}` and a template's tail close, whatever kind they open; a
   template's middle neither. A token that opens nothing gives [index + 1];
   an opener nothing closes gives End's index + 1. *)
val past_closing : t -> index -> index

(* The index of the token that starts at byte [offset], if one does. A
   binary search, for printers and asserts, not for a hot path. *)
val index_at_offset : t -> int -> index option

(* The tokens [first] up to [past] of [text] as one line: each token's own
   text, a space between two that had space or a line between them
   (KavaState.one_line). *)
val one_line : t -> string -> first:index -> past:index -> string
