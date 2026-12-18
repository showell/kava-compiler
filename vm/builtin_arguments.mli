open Roc

type t

val of_values : Heap.value Rlist.t -> t

val count : t -> int

val is_given : t -> int -> bool

val at : t -> int -> Heap.value

val is_absent : t -> int -> bool

val number_at : t -> int -> float option

val text_at : t -> int -> Text_value.t option

val values_from : t -> int -> Heap.value Rlist.t

val to_values : t -> Heap.value Rlist.t
