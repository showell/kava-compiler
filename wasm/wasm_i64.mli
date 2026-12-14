(* An i64.const immediate: kava's integer bits at run time, written as a
   signed LEB128. The one home of that immediate's encoding; the integers'
   range at run time (±2^53) is the middle's Kava_integers', not this
   module's. *)

type t = Int64.t

val write : Buffer.t -> t -> unit
