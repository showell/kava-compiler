open Roc

type t

val created : unit -> t

val cell : t -> int -> Heap.cell

val cells_issued : t -> int

val cells_in_use : t -> int

type placed = { store : t; id : int }

val placed : t -> Heap.cell -> placed

val with_property : t -> int -> Rstr.t -> Heap.value -> t
val with_item : t -> int -> int -> Heap.value -> t
val with_items_pushed : t -> int -> Heap.value Rlist.t -> t
val with_last_dropped : t -> int -> t
val with_items : t -> int -> Heap.value Rlist.t -> t
val with_entry : t -> int -> Heap.value -> Heap.value -> t
val without_entry : t -> int -> Heap.value -> t
val cleared : t -> int -> t
val with_iterator_at : t -> int -> int -> t
val with_variable : t -> int -> Heap.value -> t

type allocation_mark

val allocation_mark : t -> allocation_mark

val is_allocated_since : t -> allocation_mark -> bool

val is_free_list_empty : t -> bool

type swept = { store : t; live : int }

val swept : t -> is_reached:(int -> bool) -> swept
