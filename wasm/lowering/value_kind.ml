(* A value's wasm type, from the shape kava proved for it (the wasm design's
   3.3): a number is an f64, an integer (i32 or i64) an i64, a boolean an
   i32, a string its NaN-boxed i64 (String_layout: the tag 0xFFFA over its
   address), an array its NaN-boxed i64 (Arrays_runtime: the tag 0xFFFB over
   its record's address), carrying its items' shape, which says how its
   items are laid out (Item_layout), and an object its NaN-boxed i64
   (Objects_runtime: the tag 0xFFFC over its record's address), carrying
   its record's fields, whose entries Record_layout orders. The one home of
   that rule. A Map or a Set is its NaN-boxed i64 (Maps_runtime: the tag
   0xFFFE over its record's address), carrying its key's shape (a string or
   an integer, LANGUAGE.md 2.14) and a Map its values' shape. Every other
   shape has no kind yet and is refused by Lower_refusals before lowering. *)

(* A Boolean_i32 is always exactly 0 (false) or 1 (true): every producer
   (a literal, a comparison, `!`, a boolean item or field as stored, the
   runtime's equal and compare tests) writes one of the two. The one home of
   that rule; truth passes a boolean through unchanged, and If_conversion's
   i32.and, i32.or and widened test rely on it. *)
type t =
  | F64
  | I64
  | Boolean_i32
  | Text_boxed
  | Array_boxed of Kava_types.shape
  | Object_boxed of (string * Kava_types.shape) list
  | Map_boxed of Kava_types.shape * Kava_types.shape  (* its key's shape, its values' *)
  | Set_boxed of Kava_types.shape  (* its items' shape, each a key *)

(* A record's fields list, by its physical identity, held weakly: typing
   hands a named type's one value to its every use, so whether every field
   has a kind is read once per list, not once per use (a width-n record
   used n times cost n^2). A memo of this pure answer, invisible to every
   caller; Hashtbl.hash reads a bounded part of the list. *)
module Fields_memo = Ephemeron.K1.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let fields_kinded : bool Fields_memo.t = Fields_memo.create 16

let rec of_shape (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some F64
  | Whole _ -> Some I64
  | Boolean -> Some Boolean_i32
  | Text -> Some Text_boxed
  | Array_of item -> Option.map (fun _ -> Array_boxed item) (of_shape item)
  | Record fields ->
      let kinded =
        match Fields_memo.find_opt fields_kinded fields with
        | Some kinded -> kinded
        | None ->
            let kinded = List.for_all (fun (_, field) -> of_shape field <> None) fields in
            Fields_memo.replace fields_kinded fields kinded;
            kinded
      in
      if kinded then Some (Object_boxed fields) else None
  | Map_of (key, value) -> if is_key key && of_shape value <> None then Some (Map_boxed (key, value)) else None
  | Set_of item -> if is_key item then Some (Set_boxed item) else None
  | Big | Instance _ -> None

(* A key's or a Set's item's shape: a string or an integer, kava's only
   keys (LANGUAGE.md 2.14). *)
and is_key (shape : Kava_types.shape) : bool =
  match shape with
  | Text | Whole _ -> true
  | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> false

let value_type = function
  | F64 -> Value_type.F64
  | I64 | Text_boxed | Array_boxed _ | Object_boxed _ | Map_boxed _ | Set_boxed _ -> Value_type.I64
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
  | Map_boxed (k, v), Map_boxed (k2, v2) -> Kava_types.equal (Map_of (k, v)) (Map_of (k2, v2))
  | Set_boxed x, Set_boxed y -> Kava_types.equal x y
  | (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _ | Map_boxed _ | Set_boxed _), _ -> a = b
