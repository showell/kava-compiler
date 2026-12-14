(* A table's and a memory's limits: a minimum alone, never a maximum, made
   only by the checked constructors, so a module's limits are in range. *)

(* A table of function references of at least [min_size] entries. *)
type table = private { min_size : int }

(* A memory of at least [min_pages] pages of 64 KiB. *)
type memory = private { min_pages : int }

(* 65536: the most pages a wasm32 memory has (4 GiB). *)
val largest_pages : int

(* invalid_arg outside 0 to 2^32 - 1. *)
val table : min_size:int -> table

(* invalid_arg outside 0 to largest_pages. *)
val memory : min_pages:int -> memory
