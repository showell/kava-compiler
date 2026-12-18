type t

val empty : t

val of_ascii_byte : int -> t

val of_string : string -> t

val to_string : t -> string

val length_in_bytes : t -> int
val is_ascii : t -> bool

val length_in_utf16_units : t -> int
val is_empty : t -> bool

val byte_at : t -> int -> int

val appended : t -> t -> t

val equal : t -> t -> bool

val compare_bytes : t -> t -> int

val sub : t -> start_byte:int -> length_in_bytes:int -> t

val byte_index_from : t -> phrase:t -> from_byte:int -> int option

val last_byte_index : t -> phrase:t -> int option

val starts_with : t -> prefix:t -> bool
val ends_with : t -> suffix:t -> bool

val characters : t -> t Roc.Rlist.t

val code_unit_at : t -> int -> int

val byte_of_unit : t -> int -> int option

val byte_at_or_after_unit : t -> int -> int

val unit_of_byte : t -> int -> int

val has_pairs : t -> bool

val int32_holds : int -> bool
