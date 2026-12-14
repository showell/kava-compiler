(* An i32.const immediate (and a segment's offset): 32 bits, written as a
   signed LEB128. The one home of that immediate's encoding. *)

type t = private int32

val of_int32 : int32 -> t

val write : Buffer.t -> t -> unit
