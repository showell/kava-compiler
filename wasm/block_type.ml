(* What a block, loop or if takes and leaves: nothing, one value, or the
   parameters and results of the function type at an index. *)

type t = Empty | Value of Value_type.t | Type_index of Type_index.t
