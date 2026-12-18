module Fields_table = Hashtbl.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type layout = { order : string list; indexes : (string, int) Hashtbl.t }

type met = { names : string list; set : int; inside : (string list * int) list }

type t = {
  sets : (string, int) Hashtbl.t;
  layouts : (int, layout) Hashtbl.t;
  met : met Fields_table.t;
}

let key names = String.concat "\000" (List.sort_uniq compare names)

let names_once (fields : (string * Kava_types.shape) list) =
  let seen = Hashtbl.create (List.length fields) in
  List.filter_map (fun (name, _) -> if Hashtbl.mem seen name then None else (Hashtbl.replace seen name (); Some name)) fields

let ordered_layout order =
  let indexes = Hashtbl.create (List.length order) in
  List.iteri (fun i name -> Hashtbl.replace indexes name i) order;
  { order; indexes }

let rec records_inside sets met (shape : Kava_types.shape) : (string list * int) list =
  match shape with
  | Record fields -> (fields_met sets met fields).inside
  | Array_of item | Set_of item -> records_inside sets met item
  | Map_of (k, v) -> Long_lists.append (records_inside sets met k) (records_inside sets met v)
  | Union union -> records_inside sets met (Record (Union_facts.record_fields union))
  | Number | Whole _ | Text | Boolean | Big | Instance _ -> []

and fields_met sets met fields =
  match Fields_table.find_opt met fields with
  | Some m -> m
  | None ->
      let names = names_once fields in
      let k = key names in
      let set =
        match Hashtbl.find_opt sets k with
        | Some set -> set
        | None -> let set = Hashtbl.length sets in Hashtbl.replace sets k set; set
      in
      let inner = List.concat_map (fun (_, field) -> records_inside sets met field) fields in
      let m = { names; set; inside = (names, set) :: inner } in
      Fields_table.replace met fields m;
      m

let of_typing (typing : Typing_facts.t) : t =
  let sets = Hashtbl.create 16 and met = Fields_table.create 16 in
  let first : (int, int * string list) Hashtbl.t = Hashtbl.create 16 in
  let add (position : Lexer.source_position) shape =
    List.iter
      (fun (names, set) ->
        match Hashtbl.find_opt first set with
        | Some (offset, _) when offset <= position.offset -> ()
        | _ -> Hashtbl.replace first set (position.offset, names))
      (records_inside sets met shape)
  in
  Typing_facts.Position_map.iter add typing.binding_shapes;
  Typing_facts.Site_map.iter (fun (site : Typing_facts.site) shape -> add site.position shape) typing.operation_shapes;
  Typing_facts.Function_map.iter
    (fun _ (signature : Typing_facts.signature) ->
      List.iter (fun (p : Typing_facts.parameter) -> Option.iter (add p.position) p.shape) signature.parameters;
      Option.iter (add signature.position) (Typing_facts.result_shape signature.result))
    typing.signatures;
  let layouts = Hashtbl.create 16 in
  Hashtbl.iter (fun set (_, order) -> Hashtbl.replace layouts set (ordered_layout order)) first;
  { sets; layouts; met }

let layout_of_fields (layouts : t) (fields : (string * Kava_types.shape) list) =
  match Fields_table.find_opt layouts.met fields with
  | Some m -> Hashtbl.find layouts.layouts m.set
  | None -> (
      let names = names_once fields in
      match Hashtbl.find_opt layouts.sets (key names) with
      | Some set -> Hashtbl.find layouts.layouts set
      | None -> ordered_layout names)

let order (layouts : t) fields = (layout_of_fields layouts fields).order

let index layouts fields field =
  match Hashtbl.find_opt (layout_of_fields layouts fields).indexes field with
  | Some i -> i
  | None -> invalid_arg ("Record_layout: no field " ^ field)
