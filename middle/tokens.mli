type index = private int

type t

val of_text : string -> (t, Lexer.fault) result

val count : t -> int

val first : index
val next : index -> index

val previous : index -> index

val back : index -> int -> index
val plus : index -> int -> index

val end_index : t -> index

val get : t -> index -> Lexer.token

val lexed : t -> Lexer.token array

val start_offset : t -> index -> int
val end_offset : t -> index -> int

val past_closing : t -> index -> index

val index_at_offset : t -> int -> index option

val one_line : t -> string -> first:index -> past:index -> string
