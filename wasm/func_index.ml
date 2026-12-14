(* The index space of functions (imports first) (Index_space). *)
include Index_space.Make (struct let name = "Func_index" end) ()
