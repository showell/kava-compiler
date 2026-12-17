(* A load or a store on memory 0 with its immediate: the operation, its
   alignment as a power of two, and the offset added to the address, a u32
   in wasm32. Made only by load and store, which refuse an alignment above
   the operation's natural one (wasm refuses it, and an alignment of 64 or
   more would set multi-memory's flag bit), so a bad access can't be
   built. *)

type load_op = I32_load | I64_load | F64_load | I32_load8_u | I64_load32_u  (* the last: 4 bytes into an i64, zero-extended *)

type store_op = I32_store | I64_store | F64_store | I32_store8

type load = private { load_op : load_op; align : int; offset : int }

type store = private { store_op : store_op; align : int; offset : int }

(* The alignment the operation's width gives: 2 for four bytes, 3 for
   eight, 0 for one. *)
val natural_load_align : load_op -> int
val natural_store_align : store_op -> int

(* invalid_arg on an alignment outside 0 to the natural one, or an offset
   outside 0 to 2^32 - 1. *)
val load : load_op -> align:int -> offset:int -> load
val store : store_op -> align:int -> offset:int -> store
