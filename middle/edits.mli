(* The changes kava makes to a program's text, and the two ways to apply
   them. Roc oracle: Edits (kava/roc/Edits.roc).

   Every number here is a byte offset into the program's text. A line break
   is never removed: the line breaks inside a replaced span are written
   after its text, so every line of the output is the program's line. *)

(* The bytes [start] up to [stop], [stop] excluded. *)
type span = { start : int; stop : int }

(* An edit: [Insert] puts a text at a byte; [Replace] puts a text in place of
   a span of at least one byte, a deletion when its text is "". The type is
   private so that [replacement] is the one maker of [Replace]: an empty span
   becomes an [Insert], as the Roc's order tests an edit's span and never
   how it was made. *)
type edit = private
  | Insert of { at : int; text : string }
  | Replace of { span : span; text : string }

val insertion : int -> string -> edit

(* The bytes an edit takes: a replacement's span, an insertion's empty
   span at its byte. *)
val edit_span : edit -> span

(* [text] in place of [span]'s bytes; an [Insert] when the span is empty.
   A span that stops before it starts is kava's bug: Invalid_argument. *)
val replacement : span -> string -> edit

(* [span]'s bytes taken out: [replacement span ""]. *)
val cut : span -> edit

(* Which spaces a deletion takes besides its bytes: those before it (`x: T`
   loses the space before `: T`) or those after it (`own a` loses `own `). *)
type side = Spaces_before | Spaces_after

(* The span a deletion of [span] takes in [text]: its bytes and the spaces
   (a space, a tab or a carriage return) on [side]; or, when nothing else
   stands on its line, the spaces on both sides. *)
val deletion : string -> span -> side -> span

(* [text] with every edit made, in the order of their starts; at one start
   an insertion before a replacement, and else in the order given. Two edits
   that overlap give the start of the later one. *)
val text_with : string -> edit list -> (string, [ `Overlapping of int ]) result

(* [text] with every byte of the spans made a space, each line break kept,
   so every byte stands where it stood. *)
val blanked : string -> span list -> string
