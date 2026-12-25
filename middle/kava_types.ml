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

and union = { name : string; variants : variant list }

and variant = { tag : string; payload : (string * shape) list }

type hold = Shared | Owned | Lent | In_out

let is_value (shape : shape) : bool = match shape with Number | Whole _ | Text | Boolean | Big | Union _ -> true | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> false

let is_key (shape : shape) : bool = match shape with Text | Whole _ -> true | _ -> false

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

let tags (union : union) : string list = List.sort String.compare (Long_lists.map (fun (v : variant) -> v.tag) union.variants)

let tagged_variant (union : union) tag : variant option = List.find_opt (fun (v : variant) -> String.equal v.tag tag) union.variants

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

let equal one other =
  one == other
  ||
  match (one, other) with
  | (Number | Whole _ | Text | Boolean | Big), _ | _, (Number | Whole _ | Text | Boolean | Big) -> one = other
  | _ -> String.equal (identity one) (identity other)

