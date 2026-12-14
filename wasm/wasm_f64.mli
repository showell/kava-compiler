(* An f64.const immediate: the double's eight bytes, least significant
   first, by Int64.bits_of_float, so -0.0 and a NaN's payload keep their
   bits. The one home of that immediate's encoding. *)

type t = float

val write : Buffer.t -> t -> unit
