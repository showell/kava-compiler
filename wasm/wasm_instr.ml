(* Exactly the binary's instructions, with their immediates: branches by
   depth (0 the innermost enclosing block, loop or if), indices raw. The
   encoder's only input. The runtime's routines are to be written in it
   directly; the lowering writes through Code, whose branches are by label.

   A body is a flat sequence whose block, loop and if are each closed by an
   explicit End; the End that closes the body itself is the encoder's.
   Memory_size, Memory_grow, Memory_copy, the loads and the stores are on
   memory 0. *)

type load = I32_load | I64_load | F64_load | I32_load8_u

type store = I32_store | I64_store | F64_store | I32_store8

type t =
  (* Control. *)
  | Unreachable
  | Nop
  | Block of Block_type.t
  | Loop of Block_type.t
  | If of Block_type.t
  | Else
  | End
  | Br of int
  | Br_if of int
  (* The depth for each index, and the depth for an index past them. *)
  | Br_table of int array * int
  | Return
  | Call of Func_index.t
  | Call_indirect of Type_index.t * Table_index.t
  (* Parametric. *)
  | Drop
  | Select
  (* Variables. *)
  | Local_get of Local_index.t
  | Local_set of Local_index.t
  | Local_tee of Local_index.t
  | Global_get of Global_index.t
  | Global_set of Global_index.t
  (* Memory 0. Memory_copy (bulk memory) takes the destination, the source
     and the count of bytes, on the stack in that order. *)
  | Load of load * Memory_argument.t
  | Store of store * Memory_argument.t
  | Memory_size
  | Memory_grow
  | Memory_copy
  (* Constants. *)
  | I32_const of Wasm_i32.t
  | I64_const of Wasm_i64.t
  | F64_const of Wasm_f64.t
  | Numeric of Numeric_op.t
