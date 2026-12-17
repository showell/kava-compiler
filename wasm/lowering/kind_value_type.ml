(* A value kind's wasm type (the wasm design's 3.3): the one home of how
   wasm represents each kind (Value_kind). A number is an f64, an integer
   (i32 or i64) an i64, a boolean an i32 (0 or 1, Value_kind's rule), a
   string its NaN-boxed i64 (String_layout: the tag 0xFFFA over its
   address), an array its NaN-boxed i64 (Arrays_runtime: the tag 0xFFFB over
   its record's address), its items laid out as their shape says
   (Item_layout), an object its NaN-boxed i64 (Objects_runtime: the tag
   0xFFFC over its record's address), and a Map or a Set its NaN-boxed i64
   (Maps_runtime: the tag 0xFFFE over its record's address). *)

let of_kind : Value_kind.t -> Value_type.t = function
  | Number -> Value_type.F64
  | Integer | Text | Array _ | Object _ | Map _ | Set _ -> Value_type.I64
  | Boolean -> Value_type.I32
