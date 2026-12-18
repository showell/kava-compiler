(* A value's kind, from the shape kava proved for it: a number, an integer
   (an i32 or an i64), a boolean, a string, an array carrying its items'
   shape, an object carrying its record's fields (whose entries
   Record_layout orders), a Map carrying its key's shape (a string or an
   integer, LANGUAGE.md 2.14) and its values', or a Set carrying its items'.
   The one home of that rule, for every backend; each backend's own module
   says how a kind is represented (wasm's Kind_value_type: a number an f64,
   an integer an i64, a boolean an i32, every other kind its NaN-boxed i64).
   Every other shape has no kind yet, and a backend refuses it by name
   before lowering.

   A Boolean is always exactly 0 (false) or 1 (true) wherever a backend
   holds it as a word: every producer (a literal, a comparison, `!`, a
   boolean item or field as stored, the runtime's equal and compare tests)
   writes one of the two, an obligation on every backend. A boolean coming
   in from outside is a producer too: wasm's export boundary refuses a
   boolean parameter (Lower_exports), and a backend that takes one must
   hold it to 0 or 1 there. x86 holds it by its IR's boolean class (docs/X86.md);
   test_x86_lowering prints every producer through `===`. Truth passes a
   boolean through unchanged, and If_conversion's `and`, `or` and widened
   test rely on it. *)

type t =
  | Number
  | Integer  (* an i32 or an i64: kava's ranges, never a machine's (Kava_integers) *)
  | Boolean
  | Text
  | Array of Kava_types.shape  (* its items' shape *)
  | Object of (string * Kava_types.shape) list  (* its record's fields *)
  | Map of Kava_types.shape * Kava_types.shape  (* its key's shape, its values' *)
  | Set of Kava_types.shape  (* its items' shape, each a key *)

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

(* A union is lowered as its union record (Union_facts.lowered). *)
let rec of_shape (shape : Kava_types.shape) : t option = kind_of_lowered (Union_facts.lowered shape)

and kind_of_lowered (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some Number
  | Whole _ -> Some Integer
  | Boolean -> Some Boolean
  | Text -> Some Text
  | Array_of item -> Option.map (fun _ -> Array item) (kind_of_lowered item)
  | Record fields ->
      let kinded =
        match Fields_memo.find_opt fields_kinded fields with
        | Some kinded -> kinded
        | None ->
            let kinded = List.for_all (fun (_, field) -> kind_of_lowered field <> None) fields in
            Fields_memo.replace fields_kinded fields kinded;
            kinded
      in
      if kinded then Some (Object fields) else None
  | Map_of (key, value) -> if is_key key && kind_of_lowered value <> None then Some (Map (key, value)) else None
  | Set_of item -> if is_key item then Some (Set item) else None
  | Big | Instance _ | Union _ -> None

(* A key's or a Set's item's shape: a string or an integer, kava's only
   keys (LANGUAGE.md 2.14). *)
and is_key (shape : Kava_types.shape) : bool =
  match shape with
  | Text | Whole _ -> true
  | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ | Union _ -> false

(* Whether two kinds are one: an array's or an object's by kava's equality
   of its shape, which takes a record's fields in any order. One record's
   fields list (typing hands a named type's one value to its every use) is
   equal to itself at no cost; spelling it would cost its width at each
   value of the type the lowering meets. *)
let equal a b =
  match a, b with
  | Array x, Array y -> Kava_types.equal x y
  | Object x, Object y -> x == y || Kava_types.equal (Record x) (Record y)
  | Map (k, v), Map (k2, v2) -> Kava_types.equal (Map_of (k, v)) (Map_of (k2, v2))
  | Set x, Set y -> Kava_types.equal x y
  | (Number | Integer | Boolean | Text | Array _ | Object _ | Map _ | Set _), _ -> a = b
