(* LEB128, the one home of wasm's variable-length integers: seven bits a
   byte, least significant first, the high bit set on every byte but the
   last, never padded. An unsigned number stops when no bits are left; a
   signed one when the bits left are all copies of the sign, which the last
   byte's bit 6 carries. Roc oracle: roc-js-interpreter wasm/roc/Wasm.roc's
   append_unsigned and append_signed, and their expects at each byte
   count's edges. *)

(* [value]'s 64 bits read as unsigned (so -1L is 2^64 - 1), appended. *)
val write_unsigned : Buffer.t -> Int64.t -> unit

(* [value] in two's complement, appended. *)
val write_signed : Buffer.t -> Int64.t -> unit

(* A u32 (a count, a size, an index, a limit, an alignment, an offset),
   appended as an unsigned; invalid_arg outside 0 to 2^32 - 1, so it
   writes at most five bytes, the most wasm reads for a u32. *)
val write_u32 : Buffer.t -> int -> unit

(* 2^32 - 1, the largest u32: the one home of that bound. *)
val largest_u32 : int
