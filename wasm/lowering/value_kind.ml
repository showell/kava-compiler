(* A value's wasm type, from the shape kava proved for it (the wasm design's
   3.3): a number is an f64, an integer (i32 or i64) an i64, a boolean an
   i32, a string its NaN-boxed i64 (String_layout: the tag 0xFFFA over its
   address), an array its NaN-boxed i64 (Arrays_runtime: the tag 0xFFFB over
   its record's address), carrying its items' shape, which says how its
   items are laid out (Item_layout), and an object its NaN-boxed i64
   (Objects_runtime: the tag 0xFFFC over its record's address), carrying
   its record's fields, whose entries Record_layout orders. The one home of
   that rule; every other
   shape has no kind yet and is refused by Lower_refusals before lowering. *)

type t = F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed of Kava_types.shape | Object_boxed of (string * Kava_types.shape) list

let rec of_shape (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some F64
  | Whole _ -> Some I64
  | Boolean -> Some Boolean_i32
  | Text -> Some Text_boxed
  | Array_of item -> Option.map (fun _ -> Array_boxed item) (of_shape item)
  | Record fields ->
      if List.for_all (fun (_, field) -> of_shape field <> None) fields then Some (Object_boxed fields) else None
  | Big | Instance _ | Map_of _ | Set_of _ -> None

let value_type = function
  | F64 -> Value_type.F64
  | I64 | Text_boxed | Array_boxed _ | Object_boxed _ -> Value_type.I64
  | Boolean_i32 -> Value_type.I32

(* Whether two kinds are one: an array's or an object's by kava's equality
   of its shape, which takes a record's fields in any order. One record's
   fields list (typing hands a named type's one value to its every use) is
   equal to itself at no cost; spelling it would cost its width at each
   value of the type the lowering meets. *)
let equal a b =
  match a, b with
  | Array_boxed x, Array_boxed y -> Kava_types.equal x y
  | Object_boxed x, Object_boxed y -> x == y || Kava_types.equal (Record x) (Record y)
  | (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _), _ -> a = b
