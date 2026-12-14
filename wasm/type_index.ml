(* The index space of function types (Index_space). *)
include Index_space.Make (struct let name = "Type_index" end) ()
