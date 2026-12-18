val map : ('a -> 'b) -> 'a list -> 'b list
val mapi : (int -> 'a -> 'b) -> 'a list -> 'b list
val concat_map : ('a -> 'b list) -> 'a list -> 'b list

val append : 'a list -> 'a list -> 'a list

val combine : 'a list -> 'b list -> ('a * 'b) list
