(* A value's wasm type, from the shape kava proved for it (the wasm design's
   3.3): a number is an f64, an integer (i32 or i64) an i64, a boolean an
   i32. The one home of that rule; every other shape has no kind in this
   slice and is refused by Lower_refusals before lowering. *)

type t = F64 | I64 | Boolean_i32

let of_shape (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some F64
  | Whole _ -> Some I64
  | Boolean -> Some Boolean_i32
  | Text | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> None

let value_type = function F64 -> Value_type.F64 | I64 -> Value_type.I64 | Boolean_i32 -> Value_type.I32
