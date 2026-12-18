type slot = { path : string list; kind : Value_kind.t }

let rec record_slots (records : Record_layout.t) (fields : (string * Kava_types.shape) list) : slot list =
  let shapes = Hashtbl.create 16 in
  List.iter (fun (name, shape) -> if not (Hashtbl.mem shapes name) then Hashtbl.replace shapes name shape) fields;
  List.concat_map
    (fun name ->
      match Hashtbl.find_opt shapes name with
      | Some (Kava_types.Record inner) -> Long_lists.map (fun s -> { s with path = name :: s.path }) (record_slots records inner)
      | Some (Kava_types.Number | Kava_types.Whole _ | Kava_types.Boolean as shape) -> (
          match Value_kind.of_shape shape with
          | Some kind -> [ { path = [ name ]; kind } ]
          | None -> invalid_arg "Inline_layout: a scalar with no kind")
      | Some _ | None -> invalid_arg ("Inline_layout: the field " ^ name ^ " is no scalar and no value record"))
    (Record_layout.order records fields)

let kinds records fields = Long_lists.map (fun s -> s.kind) (record_slots records fields)

let width records fields = List.length (record_slots records fields)

let item_shift records fields =
  let n = width records fields in
  let rec log2_up k shift = if k >= n then shift else log2_up (2 * k) (shift + 1) in
  3 + log2_up 1 0

let field_range records fields key =
  let rec walk start = function
    | [] -> invalid_arg ("Inline_layout: no field " ^ key)
    | name :: rest ->
        let n = match List.assoc_opt name fields with Some (Kava_types.Record inner) -> width records inner | _ -> 1 in
        if name = key then (start, n) else walk (start + n) rest
  in
  walk 0 (Record_layout.order records fields)
