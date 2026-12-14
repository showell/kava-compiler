(* A load's or store's immediate: the alignment as a power of two (3 for
   eight bytes) and the offset added to the address, a u32 in wasm32. *)

type t = private { align : int; offset : int }

(* invalid_arg on a negative alignment, or an offset outside 0 to
   2^32 - 1. *)
val make : align:int -> offset:int -> t
