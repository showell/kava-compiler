type t =
  | Number
  | Integer
  | Boolean
  | Text
  | Array of Kava_types.shape
  | Object of (string * Kava_types.shape) list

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
  | Big | Union _ -> None

let equal a b =
  match a, b with
  | Array x, Array y -> Kava_types.equal x y
  | Object x, Object y -> x == y || Kava_types.equal (Record x) (Record y)
  | (Number | Integer | Boolean | Text | Array _ | Object _), _ -> a = b
