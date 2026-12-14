(* The VM's heap: every cell by id, and the free list. One store per
   machine, used linearly: an operation that gives a store consumes the one
   it was given, and nothing reads or writes a consumed store. Never compare
   two stores with `=`. *)

open Roc

type t
(* Abstract: today the cells as an Rlist and the free list's head. *)

val created : unit -> t
(* A heap that has issued no id. *)

(* Reading *)

val cell : t -> int -> Heap.cell
(* The cell at an issued id; crashes on an id never issued. *)

val cells_issued : t -> int
(* Ids ever issued: --counts' cells, the collect event's cells, the
   every-allocation schedule's length. Never a capacity. *)

val cells_in_use : t -> int
(* cells_issued less the free list's length. *)

(* Allocating *)

type placed = { store : t; id : int }

val placed : t -> Heap.cell -> placed
(* The id rule: the free list's head (the lowest freed id) if any, else
   cells_issued. *)

(* Writing a cell's contents; each crashes on the wrong kind of cell. *)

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

(* Temporary doors for the machine, which still holds the cells and the
   free list apart; they go when the machine holds a store. *)

val of_parts : cells:Heap.cell Rlist.t -> free:Heap.free -> t
val cells_part : t -> Heap.cell Rlist.t
val free_part : t -> Heap.free
