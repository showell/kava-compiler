(* Each record's entry order (the wasm design's 3.10, the W6 plan's 3 and its
   Q2): the one home of where an object's field sits among its entries.

   kava's equality takes a record's fields in any order (Kava_types.equal),
   so a value of `{ y, x }` may flow into a place typed `{ x, y }`; the
   entry order can't be either place's own. It is a fact of the field set,
   program-wide: the order of the first record type with those fields that
   typing proved, by the byte offset of the place it proved it at (a
   binding, an operation's site, a parameter or a function's result),
   nested records and an array's items included. Every object of the set,
   whatever order its literal or its type is written in, has its entries
   in that order; a literal evaluates its values in its own written order
   (the design's 3.9) and stores each at its field's entry. A key written
   twice keeps its first place. *)

(* Linear in the program, by construction: typing hands one record type to
   many places (a type alias's every use is the one value), so each fields
   list is read once, by its physical identity, and its set's key is
   interned to an int; a place costs a lookup, not a pass over its fields.
   A copy of a list (one typing built twice) is read again, correctly. *)

(* A record's fields list, by its physical identity: Hashtbl.hash reads a
   bounded part of it, so a lookup costs the same for any width. *)
module Fields_table = Hashtbl.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

(* A field set's entry order, with each name's index in it. *)
type layout = { order : string list; indexes : (string, int) Hashtbl.t }

(* A fields list as typing proved it: its names once, its set's id, and
   every record inside it as (names, set), itself first, outer before
   inner, in written order. *)
type met = { names : string list; set : int; inside : (string list * int) list }

type t = {
  sets : (string, int) Hashtbl.t;  (* each field set's key to its id *)
  layouts : (int, layout) Hashtbl.t;  (* each field set's id to its layout *)
  met : met Fields_table.t;  (* each fields list typing proved *)
}

(* A field set's key: its names, sorted, each once. *)
let key names = String.concat "\000" (List.sort_uniq compare names)

(* A record's names in written order, each once, its first place kept. *)
let names_once (fields : (string * Kava_types.shape) list) =
  let seen = Hashtbl.create (List.length fields) in
  List.filter_map (fun (name, _) -> if Hashtbl.mem seen name then None else (Hashtbl.replace seen name (); Some name)) fields

let ordered_layout order =
  let indexes = Hashtbl.create (List.length order) in
  List.iteri (fun i name -> Hashtbl.replace indexes name i) order;
  { order; indexes }

(* The records inside [shape], outer before inner, in written order: each
   fields list is read once, by its identity. *)
let rec records_inside sets met (shape : Kava_types.shape) : (string list * int) list =
  match shape with
  | Record fields -> (fields_met sets met fields).inside
  | Array_of item | Set_of item -> records_inside sets met item
  | Map_of (k, v) -> Long_lists.append (records_inside sets met k) (records_inside sets met v)
  | Union union -> records_inside sets met (Record (Union_facts.record_fields union))
  | Number | Whole _ | Text | Boolean | Big | Instance _ -> []

(* The fields list's names, set and records inside. *)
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
  (* Each set's first place, by byte offset; at one offset the first met. *)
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

(* The layout of the record [fields]' set: a list typing proved is looked up
   by its identity; any other is read here. *)
let layout_of_fields (layouts : t) (fields : (string * Kava_types.shape) list) =
  match Fields_table.find_opt layouts.met fields with
  | Some m -> Hashtbl.find layouts.layouts m.set
  | None -> (
      let names = names_once fields in
      match Hashtbl.find_opt layouts.sets (key names) with
      | Some set -> Hashtbl.find layouts.layouts set
      | None -> ordered_layout names)

(* The order of the record [fields]' set. *)
let order (layouts : t) fields = (layout_of_fields layouts fields).order

(* The entry index of [field] in [fields]' record. *)
let index layouts fields field =
  match Hashtbl.find_opt (layout_of_fields layouts fields).indexes field with
  | Some i -> i
  | None -> invalid_arg ("Record_layout: no field " ^ field)
