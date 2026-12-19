type width = Kava_integers.integer_type

type key = Text_key | Integer_key of width

type t =
  | Integer of width
  | Number
  | Boolean
  | Text
  | Array of t
  | Record of (string * t) list
  | Map of key * t
  | Set of key

let shape_key (shape : Kava_types.shape) : key option =
  match shape with
  | Text -> Some Text_key
  | Whole w -> Some (Integer_key w)
  | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ | Union _ -> None

let rec of_lowered (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some Number
  | Whole w -> Some (Integer w)
  | Boolean -> Some Boolean
  | Text -> Some Text
  | Array_of item -> Option.map (fun c -> Array c) (of_lowered item)
  | Record fields ->
      let classes = Long_lists.map (fun (name, field) -> (name, of_lowered field)) fields in
      if List.for_all (fun (_, c) -> c <> None) classes then Some (Record (Long_lists.map (fun (name, c) -> (name, Option.get c)) classes)) else None
  | Map_of (k, v) -> ( match shape_key k, of_lowered v with Some k, Some v -> Some (Map (k, v)) | _ -> None)
  | Set_of item -> Option.map (fun k -> Set k) (shape_key item)
  | Big | Instance _ | Union _ -> None

let of_shape (shape : Kava_types.shape) : t option = of_lowered (Union_facts.lowered shape)

let width_spelling (w : width) : string = match w with I32 -> "i32" | I64 -> "i64"

let key_spelling (k : key) : string = match k with Text_key -> "string" | Integer_key w -> width_spelling w

let rec spelling (c : t) : string =
  match c with
  | Integer w -> width_spelling w
  | Number -> "number"
  | Boolean -> "boolean"
  | Text -> "string"
  | Array item -> spelling item ^ "[]"
  | Record fields ->
      let spelled = Long_lists.map (fun (name, field) -> name ^ ": " ^ spelling field) fields in
      "{ " ^ String.concat ", " (List.sort String.compare spelled) ^ " }"
  | Map (k, v) -> "Map<" ^ key_spelling k ^ ", " ^ spelling v ^ ">"
  | Set k -> "Set<" ^ key_spelling k ^ ">"
