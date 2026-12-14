(* The arguments a builtin was called with, in order. A missing argument
   reads as undefined, as in JavaScript. Valid until the call's answer is
   written: read what you need before running a callback. Never compare
   two with `=`. *)

open Roc

type t
(* Abstract: today a copied list of the values. *)

val of_values : Heap.value Rlist.t -> t

val count : t -> int

val is_given : t -> int -> bool
(* The position is below count: String() is "", String(undefined) is
   "undefined". *)

val at : t -> int -> Heap.value
(* Undefined past the end. *)

val is_absent : t -> int -> bool
(* Missing or undefined: an optional argument left out. *)

val number_at : t -> int -> float option
(* Some only for a number. *)

val text_at : t -> int -> Text_value.t option
(* Some only for a text. *)

val values_from : t -> int -> Heap.value Rlist.t
(* The values from the position on (none past the end). *)

val to_values : t -> Heap.value Rlist.t
(* Every value, in order, for a cell that keeps them or a walk over them. *)
