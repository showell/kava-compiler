type t = private int

val unminted : t

val first : t

val nth : t -> int -> t

val compare : t -> t -> int

val to_int : t -> int
