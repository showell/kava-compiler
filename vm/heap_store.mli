(* The VM's heap: every cell by id, and the free list. One store per
   machine, mutable: an operation that gives a store writes the one it was
   given in place and gives that same store back, so a read through any
   name for it sees every write made so far, and nothing can roll a store
   back to an earlier state. A cell read before a write keeps the contents
   it held, except an object's properties (Heap.Properties), which are
   written in place too. Never compare two stores with `=`. *)

open Roc

type t
(* Abstract: each id's slot (a live cell, or a freed one holding the free
   list's next id) in a growable array private to heap_store.ml, the ids
   issued, and the free list's head. *)

val created : unit -> t
(* A heap that has issued no id. *)

(* Reading *)

val cell : t -> int -> Heap.cell
(* The cell at an issued, live id; crashes on a freed id or one never
   issued. *)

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

(* The collector's door *)

type allocation_mark
(* Abstract: the ids issued and the free list's head at one moment. *)

val allocation_mark : t -> allocation_mark

val is_allocated_since : t -> allocation_mark -> bool
(* Whether an id was issued since the mark: the ids issued or the free
   list's head moved. *)

val is_free_list_empty : t -> bool

type swept = { store : t; live : int }

val swept : t -> is_reached:(int -> bool) -> swept
(* Walks the ids from the top down and frees each unreached one (a freed
   one again too), so the free list's head is the lowest freed id; live
   counts the reached ones. *)
