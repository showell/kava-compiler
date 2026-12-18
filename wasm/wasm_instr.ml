type t =
  | Unreachable
  | Nop
  | Block of Block_type.t
  | Loop of Block_type.t
  | If of Block_type.t
  | Else
  | End
  | Br of int
  | Br_if of int
  | Br_table of int array * int
  | Return
  | Call of Func_index.t
  | Call_indirect of Type_index.t * Table_index.t
  | Drop
  | Select
  | Local_get of Local_index.t
  | Local_set of Local_index.t
  | Local_tee of Local_index.t
  | Global_get of Global_index.t
  | Global_set of Global_index.t
  | Load of Memory_access.load
  | Store of Memory_access.store
  | Memory_size
  | Memory_grow
  | Memory_copy
  | I32_const of Wasm_i32.t
  | I64_const of Wasm_i64.t
  | F64_const of Wasm_f64.t
  | Numeric of Numeric_op.t
