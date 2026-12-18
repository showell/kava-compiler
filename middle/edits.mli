type span = { start : int; stop : int }

type edit = private
  | Insert of { at : int; text : string }
  | Replace of { span : span; text : string }

val insertion : int -> string -> edit

val edit_span : edit -> span

val replacement : span -> string -> edit

val cut : span -> edit

type side = Spaces_before | Spaces_after

val deletion : string -> span -> side -> span

val text_with : string -> edit list -> (string, [ `Overlapping of int ]) result

val blanked : string -> span list -> string
