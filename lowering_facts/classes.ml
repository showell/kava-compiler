type width = Kava_integers.integer_type

type t =
  | Integer of width
  | Number
  | Boolean
  | Text
  | Array of t
  | Record of (string * t) list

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
  | Big | Union _ -> None

let of_shape (shape : Kava_types.shape) : t option = of_lowered (Union_facts.lowered shape)

let width_spelling (w : width) : string = match w with I32 -> "i32" | I64 -> "i64"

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
