(* A wasm index space (functions, types, globals, locals, tables, memories):
   a private int, so one space's index can't be passed for another's, and
   every index is a u32 (0 to 2^32 - 1). Each space is its own module made by Make, a type of
   its own: Func_index, Type_index, Global_index, Local_index, Table_index,
   Memory_index. The design has Layout make them (its 3.2); until Layout
   lands, of_int is open to the tests and the checks. *)

module type S = sig
  type t = private int

  (* invalid_arg outside 0 to 2^32 - 1, naming the space. *)
  val of_int : int -> t
end

module Make (_ : sig val name : string end) () : S
