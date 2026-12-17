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
   hold it to 0 or 1 there. No test holds the rule yet; on x86 it is X2's
   second (docs/X86.md). Truth passes a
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

(* A tagged union (LANGUAGE.md, "Tagged unions") is lowered as a record of
   scalars, its UNION RECORD: the field `tag`, an i64, its variant's index
   among the union's tags in byte order (Kava_types.tags), then one field
   for each payload field name the variants write, in tag order, each
   name's first type (a union whose variants give one name two types is
   refused by Lower_refusals: union_slot_conflict). A variant's value
   leaves the other variants' fields 0. The one home of that rule; the
   record is laid out as any record of scalars is (Record_layout's order,
   Inline_layout's slots), so a union lives as value records do: its slots
   in locals, parameters, results and inline arrays, an object only where
   a record must be one. Each union's record is one fields list, by the
   union's physical identity (typing hands an alias's one value to every
   use), and the list leads back to its union. *)
module Union_memo = Ephemeron.K1.Make (struct
  type t = Kava_types.union
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let union_records : (string * Kava_types.shape) list Union_memo.t = Union_memo.create 16
let record_unions : Kava_types.union Fields_memo.t = Fields_memo.create 16

let union_fields (union : Kava_types.union) : (string * Kava_types.shape) list =
  match Union_memo.find_opt union_records union with
  | Some fields -> fields
  | None ->
      let seen = Hashtbl.create 8 in
      let slots = ref [] in
      List.iter
        (fun tag ->
          match Kava_types.tagged_variant union tag with
          | Some (v : Kava_types.variant) ->
              List.iter
                (fun (name, shape) ->
                  if not (Hashtbl.mem seen name) then begin
                    Hashtbl.replace seen name ();
                    slots := (name, shape) :: !slots
                  end)
                v.payload
          | None -> ())
        (Kava_types.tags union);
      let fields = ("tag", Kava_types.Whole I64) :: List.rev !slots in
      Union_memo.replace union_records union fields;
      Fields_memo.replace record_unions fields union;
      fields

(* The union a record's fields list lowers, if it is a union record. *)
let record_union fields : Kava_types.union option = Fields_memo.find_opt record_unions fields

(* A variant's tag's number: its index among the union's tags. *)
let tag_number (union : Kava_types.union) tag : int =
  let rec find index = function [] -> invalid_arg ("Value_kind: no tag " ^ tag) | each :: rest -> if String.equal each tag then index else find (index + 1) rest in
  find 0 (Kava_types.tags union)

(* A payload field name two variants give two types, if one does. *)
let union_slot_conflict (union : Kava_types.union) : string option =
  let fields = union_fields union in
  List.find_map
    (fun (v : Kava_types.variant) ->
      List.find_map
        (fun (name, shape) -> match List.assoc_opt name fields with Some first when not (Kava_types.equal first shape) -> Some name | _ -> None)
        v.payload)
    union.variants

(* A union literal's parts as its union record's: the tag as its number,
   the variant's fields in written order, then 0 (or false) for each other
   field. Any other record's parts as they are. *)
let literal_parts fields (parts : Ast.object_part list) : Ast.object_part list =
  match (record_union fields, parts) with
  | Some union, Field { key = "tag"; value = Text tag } :: rest ->
      let written = List.filter_map (fun (part : Ast.object_part) -> match part with Field { key; _ } -> Some key | Object_spread _ -> None) rest in
      let zero (shape : Kava_types.shape) : Ast.expression = match shape with Boolean -> Boolean false | Number -> Number (0.0, Decimal) | _ -> Number (0.0, Integer) in
      let missing =
        List.filter_map (fun (name, shape) -> if name = "tag" || List.mem name written then None else Some (Ast.Field { key = name; value = zero shape })) fields
      in
      Long_lists.append (Ast.Field { key = "tag"; value = Number (float_of_int (tag_number union tag), Integer) } :: rest) missing
  | _ -> parts

(* A shape with every union in it written as its union record; a shape
   with none is itself (physically), so the memos keyed by a fields list
   still meet typing's one value. *)
let lowered_records : (string * Kava_types.shape) list Fields_memo.t = Fields_memo.create 16

let rec lowered (shape : Kava_types.shape) : Kava_types.shape =
  match shape with
  | Union union -> Record (union_fields union)
  | Array_of item -> let l = lowered item in if l == item then shape else Array_of l
  | Set_of item -> let l = lowered item in if l == item then shape else Set_of l
  | Map_of (key, value) -> let l = lowered value in if l == value then shape else Map_of (key, l)
  | Record fields -> (
      match Fields_memo.find_opt lowered_records fields with
      | Some found -> if found == fields then shape else Record found
      | None ->
          let changed = ref false in
          let mapped = Long_lists.map (fun (name, field) -> let l = lowered field in if not (l == field) then changed := true; (name, l)) fields in
          let found = if !changed then mapped else fields in
          Fields_memo.replace lowered_records fields found;
          if found == fields then shape else Record found)
  | Number | Whole _ | Text | Boolean | Big | Instance _ -> shape

let rec of_shape (shape : Kava_types.shape) : t option = kind_of_lowered (lowered shape)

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
