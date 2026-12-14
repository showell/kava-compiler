(* The index space of a function's locals (its parameters first) (Index_space). *)
include Index_space.Make (struct let name = "Local_index" end) ()
