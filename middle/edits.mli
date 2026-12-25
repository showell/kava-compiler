type span = { start : int; stop : int }

type side = Spaces_before | Spaces_after

val deletion : string -> span -> side -> span

val blanked : string -> span list -> string
