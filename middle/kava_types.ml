(* Kava's types. Roc oracle: KavaTypes. *)

type shape =
  | Number
  | Whole of Kava_integers.integer_type
  | Text
  | Boolean
  | Big
  | Array_of of shape
  | Record of (string * shape) list
  | Instance of string
  | Map_of of shape * shape
  | Set_of of shape
  | Union of union

(* A tagged union (LANGUAGE.md, "Tagged unions"): declared only as a type
   alias's whole definition, so it carries that alias's name for messages.
   Each variant is its tag and its payload, the fields after `tag`, in
   written order; every payload field is a scalar (Type_aliases holds it). *)
and union = { name : string; variants : variant list }

and variant = { tag : string; payload : (string * shape) list }

type hold = Shared | Owned | Lent | In_out

let is_value (shape : shape) : bool = match shape with Number | Whole _ | Text | Boolean | Big | Union _ -> true | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> false

let is_key (shape : shape) : bool = match shape with Text | Whole _ -> true | _ -> false

(* String.compare is the order of the bytes, a text before every longer
   one it begins: KavaTypes.byte_order. *)
let rec spelling = function
  | Number -> "number"
  | Whole I32 -> "i32"
  | Whole I64 -> "i64"
  | Text -> "string"
  | Boolean -> "boolean"
  | Big -> "bigint"
  | Array_of inner -> spelling inner ^ "[]"
  | Record fields ->
    let spelled = Long_lists.map (fun (name, field) -> name ^ ": " ^ spelling field) fields in
    "{ " ^ String.concat ", " (List.sort String.compare spelled) ^ " }"
  | Instance class_name -> class_name
  | Map_of (key, value) -> "Map<" ^ spelling key ^ ", " ^ spelling value ^ ">"
  | Set_of item -> "Set<" ^ spelling item ^ ">"
  | Union union -> union.name

(* A union's tags, in the order of their bytes: the one order every reader
   of a union's tags uses (a variant's index among them is its tag's number
   on the compiled targets). *)
let tags (union : union) : string list = List.sort String.compare (Long_lists.map (fun (v : variant) -> v.tag) union.variants)

(* The variant of [union] whose tag is [tag]. *)
let tagged_variant (union : union) tag : variant option = List.find_opt (fun (v : variant) -> String.equal v.tag tag) union.variants

(* A type's spelling with a class's name marked, so no class spells like a
   scalar: a class a program names `number` is a class. *)
let rec identity = function
  | Instance class_name -> "class " ^ class_name
  | Array_of inner -> identity inner ^ "[]"
  | Record fields ->
    let spelled = Long_lists.map (fun (name, field) -> name ^ ": " ^ identity field) fields in
    "{ " ^ String.concat ", " (List.sort String.compare spelled) ^ " }"
  | Map_of (key, value) -> "Map<" ^ identity key ^ ", " ^ identity value ^ ">"
  | Set_of item -> "Set<" ^ identity item ^ ">"
  | Union union ->
    let variant (v : variant) = identity (Record (("tag", Text) :: v.payload)) ^ " " ^ v.tag in
    "union " ^ String.concat " | " (List.sort String.compare (Long_lists.map variant union.variants))
  | (Number | Whole _ | Text | Boolean | Big) as scalar -> spelling scalar

(* A scalar by its constructor; any other type by its identity, a record's
   fields in any order. A type is equal to itself at no cost: typing hands
   a named type's one value to its every use, and spelling it there cost
   the type's width at each use. *)
let equal one other =
  one == other
  ||
  match (one, other) with
  | (Number | Whole _ | Text | Boolean | Big), _ | _, (Number | Whole _ | Text | Boolean | Big) -> one = other
  | _ -> String.equal (identity one) (identity other)

(* The check of a value [depth] arrays deep, its items named apart from
   those of the arrays around it: KavaTypes.check_at_depth. *)
let rec check_at_depth shape subject depth =
  let numbered word = word ^ string_of_int depth in
  match shape with
  | Number -> "typeof " ^ subject ^ " === \"number\""
  | Whole I32 -> "$kava_is_i32(" ^ subject ^ ")"
  | Whole I64 -> "$kava_is_i64(" ^ subject ^ ")"
  | Text -> "typeof " ^ subject ^ " === \"string\""
  | Boolean -> "typeof " ^ subject ^ " === \"boolean\""
  | Big -> "typeof " ^ subject ^ " === \"bigint\""
  | Array_of inner ->
    let item = numbered "$kava_item_" in
    let each = check_at_depth inner item (depth + 1) in
    "(Array.isArray(" ^ subject ^ ") && " ^ subject ^ ".every((" ^ item ^ ") => " ^ each ^ "))"
  | Record fields ->
    let names = Long_lists.map (fun (name, _) -> "\"" ^ name ^ "\"") fields in
    let checks = Long_lists.map (fun (name, field) -> check_at_depth field (subject ^ "." ^ name) depth) fields in
    let whole = "$kava_is_record(" ^ subject ^ ", [" ^ String.concat ", " names ^ "])" in
    "(" ^ String.concat " && " (whole :: checks) ^ ")"
  | Instance class_name -> subject ^ " instanceof " ^ class_name
  | Map_of (key, value) ->
    let named = numbered "$kava_key_" and held = numbered "$kava_value_" in
    let keys = check_at_depth key named (depth + 1) and values = check_at_depth value held (depth + 1) in
    let every = "Array.from(" ^ subject ^ ").every(([" ^ named ^ ", " ^ held ^ "]) => " ^ keys ^ " && " ^ values ^ ")" in
    "(" ^ subject ^ " instanceof Map && " ^ every ^ ")"
  | Set_of item ->
    let named = numbered "$kava_member_" in
    let each = check_at_depth item named (depth + 1) in
    "(" ^ subject ^ " instanceof Set && Array.from(" ^ subject ^ ").every((" ^ named ^ ") => " ^ each ^ "))"
  | Union union ->
    let variant (v : variant) =
      let names = Long_lists.map (fun (name, _) -> "\"" ^ name ^ "\"") (("tag", Text) :: v.payload) in
      let checks = Long_lists.map (fun (name, field) -> check_at_depth field (subject ^ "." ^ name) depth) v.payload in
      let whole = "$kava_is_record(" ^ subject ^ ", [" ^ String.concat ", " names ^ "])" in
      "(" ^ String.concat " && " (whole :: (subject ^ ".tag === \"" ^ v.tag ^ "\"") :: checks) ^ ")"
    in
    "(" ^ String.concat " || " (Long_lists.map variant union.variants) ^ ")"

let check_text shape subject = check_at_depth shape subject 1
