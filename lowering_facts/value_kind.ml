type t =
  | Number
  | Integer
  | Boolean
  | Text
  | Array of Kava_types.shape
  | Object of (string * Kava_types.shape) list
  | Map of Kava_types.shape * Kava_types.shape
  | Set of Kava_types.shape

module Fields_memo = Ephemeron.K1.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let fields_kinded : bool Fields_memo.t = Fields_memo.create 16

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

and is_key (shape : Kava_types.shape) : bool =
  match shape with
  | Text | Whole _ -> true
  | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ | Union _ -> false

let equal a b =
  match a, b with
  | Array x, Array y -> Kava_types.equal x y
  | Object x, Object y -> x == y || Kava_types.equal (Record x) (Record y)
  | Map (k, v), Map (k2, v2) -> Kava_types.equal (Map_of (k, v)) (Map_of (k2, v2))
  | Set x, Set y -> Kava_types.equal x y
  | (Number | Integer | Boolean | Text | Array _ | Object _ | Map _ | Set _), _ -> a = b
